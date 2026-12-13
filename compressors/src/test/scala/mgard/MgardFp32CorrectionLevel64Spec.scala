/*
 * ReMoZ | mgard | MgardFp32CorrectionLevel64Spec
 *
 * - Equal mass then restriction then old-mesh Thomas correction.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

/** Exact composed correction checks at separated hierarchy depths. */
class MgardFp32CorrectionLevel64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def value(word: BigInt): Float =
    java.lang.Float.intBitsToFloat(word.toInt)

  private def massRestriction(input: Seq[BigInt], level: Int): Seq[BigInt] = {
    val result = input.toArray
    MgardFp32MassRestrictionSchedule64.MassRows.filter(
      _.level == level).foreach { row =>
      val center = (value(input(row.centerAddress)) *
        value(row.diagonalCoefficientBits)).toFloat
      val lowerSum = if (row.hasLower) {
        val lower = (value(input(row.lowerAddress)) *
          value(row.lowerCoefficientBits)).toFloat
        (lower + center).toFloat
      } else center
      result(row.targetAddress) = bits(if (row.hasUpper) {
        val upper = (value(input(row.upperAddress)) *
          value(row.upperCoefficientBits)).toFloat
        (lowerSum + upper).toFloat
      } else lowerSum)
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

  private def solvePrefix(input: Seq[BigInt], level: Int): Seq[BigInt] = {
    val rows = MgardFp32MassMatrixSchedule64.Rows.filter(_.level == level)
    val diagonal = rows.map(row => value(row.diagonalBits)).toArray
    val rhs = rows.map(row => value(input(row.valueAddress))).toArray
    for (index <- 1 until rows.size) {
      val weight = (value(rows(index).lowerBits) /
        diagonal(index - 1)).toFloat
      diagonal(index) = (diagonal(index) -
        (weight * value(rows(index - 1).upperBits)).toFloat).toFloat
      rhs(index) = (rhs(index) -
        (weight * rhs(index - 1)).toFloat).toFloat
    }
    val solution = Array.fill(rows.size)(0.0F)
    solution(rows.size - 1) = (rhs.last / diagonal.last).toFloat
    for (index <- rows.size - 2 to 0 by -1) {
      val numerator = (rhs(index) -
        (value(rows(index).upperBits) * solution(index + 1)).toFloat).toFloat
      solution(index) = (numerator / diagonal(index)).toFloat
    }
    val result = input.toArray
    rows.indices.foreach { index =>
      result(rows(index).valueAddress) = bits(solution(index))
    }
    result.toSeq
  }

  private def expected(input: Seq[BigInt], level: Int): Seq[BigInt] =
    solvePrefix(massRestriction(input, level), level)

  behavior of "MgardFp32CorrectionLevel64"

  it should "equal mass then restriction then old-mesh Thomas correction" in {
    val input = (0 until 64).map(index =>
      bits((0.5F - index.toFloat * 0.0078125F).toFloat))
    test(new MgardFp32CorrectionLevel64)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      Seq(2, 6).foreach { level =>
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.io.cfg.bits.level.poke(level.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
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
        val wanted = expected(input, level)
        var index = 0
        var cycles = 0
        while (index < 64 && cycles < 100000) {
          val ready = cycles % 7 != 3
          dut.io.out.ready.poke(ready.B)
          if (dut.io.out.valid.peek().litToBoolean) {
            dut.io.out.bits.samples(0).expect(wanted(index).U)
            dut.io.out.bits.frameStart.expect((index == 0).B)
            dut.io.out.bits.frameEnd.expect((index == 63).B)
            if (ready) index += 1
          }
          dut.clock.step()
          cycles += 1
        }
        assert(index == 64,
          s"MGARD correction level $level emitted only $index values")
      }
    }
  }
}
