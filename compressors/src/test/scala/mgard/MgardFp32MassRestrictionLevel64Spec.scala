/*
 * ReMoZ | mgard | MgardFp32MassRestrictionLevel64Spec
 *
 * - Cover every current row and every new-node restriction once.
 * - Match exact ordered arithmetic at coarse medium and fine levels.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Exact schedule, representative-level, framing, and stall checks. */
class MgardFp32MassRestrictionLevel64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  import MgardFp32MassRestrictionSchedule64._

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def value(word: BigInt): Float =
    java.lang.Float.intBitsToFloat(word.toInt)

  private def massRow(row: MassRow, input: Seq[BigInt]): BigInt = {
    val center = (value(input(row.centerAddress)) *
      value(row.diagonalCoefficientBits)).toFloat
    val lowerAdded = if (row.hasLower) {
      val lower = (value(input(row.lowerAddress)) *
        value(row.lowerCoefficientBits)).toFloat
      (lower + center).toFloat
    } else center
    val result = if (row.hasUpper) {
      val upper = (value(input(row.upperAddress)) *
        value(row.upperCoefficientBits)).toFloat
      (lowerAdded + upper).toFloat
    } else lowerAdded
    bits(result)
  }

  private def expected(input: Seq[BigInt], level: Int): Seq[BigInt] = {
    val result = input.toArray
    MassRows.filter(_.level == level).foreach { row =>
      result(row.targetAddress) = massRow(row, input)
    }
    MgardFp32ProlongationSchedule64.Operations.filter(
      _.level == level).foreach { operation =>
      val middle = value(result(operation.targetAddress))
      val leftDelta = ((middle * value(operation.leftWeightBits)).toFloat *
        value(operation.reciprocalWidthBits)).toFloat
      val rightDelta = ((middle * value(operation.rightWeightBits)).toFloat *
        value(operation.reciprocalWidthBits)).toFloat
      result(operation.leftAddress) = bits(
        (value(result(operation.leftAddress)) + leftDelta).toFloat)
      result(operation.rightAddress) = bits(
        (value(result(operation.rightAddress)) + rightDelta).toFloat)
    }
    result.toSeq
  }

  private def configure(
      dut: MgardFp32MassRestrictionLevel64,
      level: Int): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.io.cfg.bits.level.poke(level.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendFrame(
      dut: MgardFp32MassRestrictionLevel64,
      samples: Seq[BigInt]): Unit = {
    samples.zipWithIndex.foreach { case (sample, index) =>
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.in.bits.samples(0).poke(sample.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == 63).B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
  }

  behavior of "MgardFp32MassRestrictionSchedule64"

  it should "cover every current row and every new-node restriction once" in {
    assert(MassRows.size == 131)
    (1 to 6).foreach { level =>
      val rows = MassRows.filter(_.level == level)
      assert(rows.size == MgardFp32ProlongationSchedule64.Shapes(level))
      assert(rows.map(_.targetAddress).distinct.size == rows.size)
      val restrictions = MgardFp32ProlongationSchedule64.Operations.filter(
        _.level == level)
      assert(restrictions.size ==
        MgardFp32ProlongationSchedule64.Shapes(level) -
          MgardFp32ProlongationSchedule64.Shapes(level - 1))
    }
  }

  behavior of "MgardFp32MassRestrictionLevel64"

  it should "match exact ordered arithmetic at coarse medium and fine levels" in {
    val input = (0 until 64).map(index =>
      bits((index.toFloat * 0.03125F - 0.75F).toFloat))
    test(new MgardFp32MassRestrictionLevel64) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      Seq(1, 3, 6).foreach { level =>
        configure(dut, level)
        sendFrame(dut, input)
        val wanted = expected(input, level)
        var index = 0
        var cycles = 0
        while (index < 64 && cycles < 50000) {
          val ready = level != 6 || cycles % 5 != 2
          dut.io.out.ready.poke(ready.B)
          if (dut.io.out.valid.peek().litToBoolean) {
            dut.io.out.bits.samples(0).expect(wanted(index).U)
            dut.io.out.bits.nSamples.expect(1.U)
            dut.io.out.bits.frameStart.expect((index == 0).B)
            dut.io.out.bits.frameEnd.expect((index == 63).B)
            if (ready) index += 1
          }
          dut.clock.step()
          cycles += 1
        }
        assert(index == 64,
          s"MGARD mass/restriction level $level emitted only $index values")
      }
    }
  }

  it should "reject invalid configuration and malformed framing" in {
    test(new MgardFp32MassRestrictionLevel64) { dut =>
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.level.poke(0.U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      configure(dut, 2)
      dut.io.in.bits.samples(0).poke(bits(1.0F).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
