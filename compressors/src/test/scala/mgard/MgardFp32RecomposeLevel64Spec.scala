/*
 * ReMoZ | mgard | MgardFp32RecomposeLevel64Spec
 *
 * - Match the upstream one-level inverse operation order.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

/** Exact one-level inverse composition and output-stability validation. */
class MgardFp32RecomposeLevel64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def value(word: BigInt): Float =
    java.lang.Float.intBitsToFloat(word.toInt)

  private def prolong(input: Seq[BigInt], level: Int): Seq[BigInt] = {
    val result = input.toArray
    MgardFp32ProlongationSchedule64.Operations.filter(
      _.level == level).foreach { operation =>
      val left = (value(result(operation.leftAddress)) *
        value(operation.leftWeightBits)).toFloat
      val right = (value(result(operation.rightAddress)) *
        value(operation.rightWeightBits)).toFloat
      val interpolated = ((left + right).toFloat *
        value(operation.reciprocalWidthBits)).toFloat
      result(operation.targetAddress) = bits(
        (value(result(operation.targetAddress)) + interpolated).toFloat)
    }
    result.toSeq
  }

  private def correction(input: Seq[BigInt], level: Int): Seq[BigInt] = {
    val restricted = input.toArray
    MgardFp32MassRestrictionSchedule64.MassRows.filter(
      _.level == level).foreach { row =>
      val center = (value(input(row.centerAddress)) *
        value(row.diagonalCoefficientBits)).toFloat
      val lowerSum = if (row.hasLower) {
        val lower = (value(input(row.lowerAddress)) *
          value(row.lowerCoefficientBits)).toFloat
        (lower + center).toFloat
      } else center
      restricted(row.targetAddress) = bits(if (row.hasUpper) {
        val upper = (value(input(row.upperAddress)) *
          value(row.upperCoefficientBits)).toFloat
        (lowerSum + upper).toFloat
      } else lowerSum)
    }
    MgardFp32ProlongationSchedule64.Operations.filter(
      _.level == level).foreach { operation =>
      val middle = value(restricted(operation.targetAddress))
      val leftDelta = ((middle * value(operation.leftWeightBits)).toFloat *
        value(operation.reciprocalWidthBits)).toFloat
      val rightDelta = ((middle * value(operation.rightWeightBits)).toFloat *
        value(operation.reciprocalWidthBits)).toFloat
      restricted(operation.leftAddress) = bits(
        (value(restricted(operation.leftAddress)) + leftDelta).toFloat)
      restricted(operation.rightAddress) = bits(
        (value(restricted(operation.rightAddress)) + rightDelta).toFloat)
    }
    val rows = MgardFp32MassMatrixSchedule64.Rows.filter(_.level == level)
    val diagonal = rows.map(row => value(row.diagonalBits)).toArray
    val rhs = rows.map(row => value(restricted(row.valueAddress))).toArray
    for (index <- 1 until rows.size) {
      val weight = (value(rows(index).lowerBits) /
        diagonal(index - 1)).toFloat
      diagonal(index) = (diagonal(index) -
        (weight * value(rows(index - 1).upperBits)).toFloat).toFloat
      rhs(index) = (rhs(index) -
        (weight * rhs(index - 1)).toFloat).toFloat
    }
    val solved = Array.fill(rows.size)(0.0F)
    solved(rows.size - 1) = (rhs.last / diagonal.last).toFloat
    for (index <- rows.size - 2 to 0 by -1) {
      val numerator = (rhs(index) -
        (value(rows(index).upperBits) * solved(index + 1)).toFloat).toFloat
      solved(index) = (numerator / diagonal(index)).toFloat
    }
    val result = restricted.toArray
    rows.indices.foreach { index =>
      result(rows(index).valueAddress) = bits(solved(index))
    }
    result.toSeq
  }

  private def expected(input: Seq[BigInt], level: Int): Seq[BigInt] = {
    val oldCount = MgardFp32ProlongationSchedule64.Shapes(level - 1)
    val levelCount = MgardFp32ProlongationSchedule64.Shapes(level)
    val buffer = Array.fill(64)(bits(0.0F))
    for (index <- oldCount until levelCount) buffer(index) = input(index)
    val corrected = correction(buffer.toSeq, level).toArray
    for (index <- 0 until oldCount) {
      corrected(index) = bits(
        (value(corrected(index)) - value(input(index))).toFloat)
    }
    for (index <- oldCount until levelCount) corrected(index) = bits(0.0F)
    val prolonged = prolong(corrected.toSeq, level)
    val result = input.toArray
    for (index <- 0 until oldCount) {
      result(index) = prolonged(index) ^ BigInt("80000000", 16)
    }
    for (index <- oldCount until levelCount) {
      result(index) = bits(
        (value(result(index)) - value(prolonged(index))).toFloat)
    }
    result.toSeq
  }

  behavior of "MgardFp32RecomposeLevel64"

  it should "match the upstream one-level inverse operation order" in {
    val level = 2
    val input = (0 until 64).map(index =>
      bits((0.875F - index.toFloat * 0.0234375F).toFloat))
    val wanted = expected(input, level)
    test(new MgardFp32RecomposeLevel64)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.level.poke(level.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      input.zipWithIndex.foreach { case (sample, index) =>
        dut.io.in.bits.samples(0).poke(sample.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 63).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }
      var index = 0
      var cycles = 0
      while (index < 64 && cycles < 100000) {
        val ready = cycles % 6 != 2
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
      assert(index == 64, s"received only $index recomposed samples")
    }
  }
}
