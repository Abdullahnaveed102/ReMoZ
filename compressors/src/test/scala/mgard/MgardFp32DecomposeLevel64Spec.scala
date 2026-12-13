/*
 * ReMoZ | mgard | MgardFp32DecomposeLevel64Spec
 *
 * - Match the upstream operation order at all six levels.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import java.nio.{ByteBuffer, ByteOrder}
import modularhwcomp.testutil.Mgard64Reference
import org.scalatest.flatspec.AnyFlatSpec

/** Exact one-level forward composition, framing, and stall validation. */
class MgardFp32DecomposeLevel64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def value(word: BigInt): Float =
    java.lang.Float.intBitsToFloat(word.toInt)

  private def oracleWords(fileName: String): IndexedSeq[BigInt] = {
    val payload = Mgard64Reference.bytes(fileName)
    require(payload.length == 256)
    val bytes = ByteBuffer.wrap(payload).order(ByteOrder.LITTLE_ENDIAN)
    (0 until 64).map(_ => BigInt(bytes.getInt() & 0xffffffffL))
  }

  private def prolong(input: Seq[BigInt], level: Int): Seq[BigInt] = {
    val result = input.toArray
    MgardFp32ProlongationSchedule64.Operations.filter(
      _.level == level).foreach { operation =>
      val left = (value(result(operation.leftAddress)) *
        value(operation.leftWeightBits)).toFloat
      val right = (value(result(operation.rightAddress)) *
        value(operation.rightWeightBits)).toFloat
      val interpolated = (((left + right).toFloat *
        value(operation.reciprocalWidthBits)).toFloat)
      result(operation.targetAddress) = bits(
        (value(result(operation.targetAddress)) + interpolated).toFloat)
    }
    result.toSeq
  }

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

  private def correction(input: Seq[BigInt], level: Int): Seq[BigInt] = {
    val restricted = massRestriction(input, level)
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
    val predictedInput = input.indices.map(index =>
      if (index < oldCount) input(index) else bits(0.0F))
    val predicted = prolong(predictedInput, level)
    val values = input.toArray
    val residualBuffer = Array.fill(64)(bits(0.0F))
    for (index <- oldCount until levelCount) {
      val residual = (value(values(index)) - value(predicted(index))).toFloat
      values(index) = bits(residual)
      residualBuffer(index) = bits(residual)
    }
    val corrected = correction(residualBuffer.toSeq, level)
    for (index <- 0 until oldCount) {
      values(index) = bits((value(values(index)) +
        value(corrected(index))).toFloat)
    }
    values.toSeq
  }

  behavior of "MgardFp32DecomposeLevel64"

  it should "match the upstream operation order at all six levels" in {
    val natural = (0 until 64).map(index =>
      bits((index.toFloat * index.toFloat / 64.0F).toFloat))
    val input = MgardFp32HierarchyProfile64.AddressOrder.map(
      natural).toIndexedSeq
    test(new MgardFp32DecomposeLevel64)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var current = input
      for (level <- 6 to 1 by -1) {
      val wanted = oracleWords(s"forward_after_level_$level.bin")
      dut.io.cfg.bits.level.poke(level.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      current.zipWithIndex.foreach { case (sample, index) =>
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
        val ready = cycles % 5 != 1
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
      assert(index == 64, s"received only $index decomposed samples")
      current = wanted.toIndexedSeq
      }
    }
  }
}
