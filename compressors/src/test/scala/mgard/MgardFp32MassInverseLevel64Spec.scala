/*
 * ReMoZ | mgard | MgardFp32MassInverseLevel64Spec
 *
 * - Publish exact symmetric tridiagonal rows at every old mesh.
 * - Compose the generic solver at coarse medium and fine levels.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** MGARD row-schedule and all representative level wrapper checks. */
class MgardFp32MassInverseLevel64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  import MgardFp32MassMatrixSchedule64._

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def value(word: BigInt): Float =
    java.lang.Float.intBitsToFloat(word.toInt)

  private def solve(level: Int, rhsInput: Seq[BigInt]): Seq[BigInt] = {
    val rows = Rows.filter(_.level == level)
    val diagonal = rows.map(row => value(row.diagonalBits)).toArray
    val rhs = rows.map(row => value(rhsInput(row.valueAddress))).toArray
    for (index <- 1 until rows.size) {
      val weight = (value(rows(index).lowerBits) /
        diagonal(index - 1)).toFloat
      diagonal(index) = (diagonal(index) -
        (weight * value(rows(index - 1).upperBits)).toFloat).toFloat
      rhs(index) = (rhs(index) - (weight * rhs(index - 1)).toFloat).toFloat
    }
    val solution = Array.fill(rows.size)(0.0F)
    solution(rows.size - 1) = (rhs.last / diagonal.last).toFloat
    for (index <- rows.size - 2 to 0 by -1) {
      val numerator = (rhs(index) -
        (value(rows(index).upperBits) * solution(index + 1)).toFloat).toFloat
      solution(index) = (numerator / diagonal(index)).toFloat
    }
    val result = rhsInput.toArray
    rows.indices.foreach { index =>
      result(rows(index).valueAddress) = bits(solution(index))
    }
    result.toSeq
  }

  private def configure(dut: MgardFp32MassInverseLevel64, level: Int): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.io.cfg.bits.level.poke(level.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  behavior of "MgardFp32MassMatrixSchedule64"

  it should "publish exact symmetric tridiagonal rows at every old mesh" in {
    assert(Rows.size == 69)
    (1 to 6).foreach { level =>
      val rows = Rows.filter(_.level == level)
      assert(rows.size == OrderByLevel(level))
      assert(rows.map(_.rowIndex) == rows.indices)
      assert(rows.head.lowerBits == bits(0.0F))
      assert(rows.last.upperBits == bits(0.0F))
      assert(rows.map(_.valueAddress).sorted == rows.indices)
      rows.indices.dropRight(1).foreach { index =>
        assert(rows(index).upperBits == rows(index + 1).lowerBits)
      }
    }
  }

  behavior of "MgardFp32MassInverseLevel64"

  it should "compose the generic solver at coarse medium and fine levels" in {
    val input = (0 until 64).map(index =>
      bits((0.125F + index.toFloat * 0.03125F).toFloat))
    test(new MgardFp32MassInverseLevel64) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      Seq(1, 3, 6).foreach { level =>
        configure(dut, level)
        input.zipWithIndex.foreach { case (sample, index) =>
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.samples(0).poke(sample.U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == 63).B)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)
        }
        val expected = solve(level, input)
        var index = 0
        var cycles = 0
        while (index < 64 && cycles < 50000) {
          val ready = cycles % 5 != 2
          dut.io.out.ready.poke(ready.B)
          if (dut.io.out.valid.peek().litToBoolean) {
            dut.io.out.bits.samples(0).expect(expected(index).U)
            dut.io.out.bits.nSamples.expect(1.U)
            dut.io.out.bits.frameStart.expect((index == 0).B)
            dut.io.out.bits.frameEnd.expect((index == 63).B)
            if (ready) index += 1
          }
          dut.clock.step()
          cycles += 1
        }
        assert(index == 64,
          s"MGARD mass inverse level $level emitted only $index values")
      }
    }
  }
}
