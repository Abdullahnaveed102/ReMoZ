/*
 * ReMoZ | mgard | MgardFp32ProlongationLevel64Spec
 *
 * - Cover each noncoarse hierarchy position exactly once.
 * - Match the ordered reference expression at all six levels.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** All-level exactness, framing, invalid-command, and stall checks. */
class MgardFp32ProlongationLevel64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  import MgardFp32ProlongationSchedule64._

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def value(word: BigInt): Float =
    java.lang.Float.intBitsToFloat(word.toInt)
  private def ordered(
      target: BigInt,
      left: BigInt,
      right: BigInt,
      leftWeight: BigInt,
      rightWeight: BigInt,
      reciprocal: BigInt): BigInt = {
    val leftProduct = (value(left) * value(leftWeight)).toFloat
    val rightProduct = (value(right) * value(rightWeight)).toFloat
    val sum = (leftProduct + rightProduct).toFloat
    val scaled = (sum * value(reciprocal)).toFloat
    bits((value(target) + scaled).toFloat)
  }

  private def expected(input: Seq[BigInt], level: Int): Seq[BigInt] = {
    val result = input.toArray
    Operations.filter(_.level == level).foreach { operation =>
      result(operation.targetAddress) = ordered(
        result(operation.targetAddress),
        result(operation.leftAddress),
        result(operation.rightAddress),
        operation.leftWeightBits,
        operation.rightWeightBits,
        operation.reciprocalWidthBits)
    }
    result.toSeq
  }

  private def configure(
      dut: MgardFp32ProlongationLevel64,
      level: Int): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.io.cfg.bits.level.poke(level.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendFrame(
      dut: MgardFp32ProlongationLevel64,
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

  private def receiveFrame(
      dut: MgardFp32ProlongationLevel64,
      expectedSamples: Seq[BigInt],
      stall: Boolean = false): Unit = {
    var index = 0
    var cycles = 0
    while (index < 64 && cycles < 20000) {
      val ready = !stall || cycles % 4 != 1
      dut.io.out.ready.poke(ready.B)
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.samples(0).expect(expectedSamples(index).U)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index == 63).B)
        if (ready) index += 1
      }
      dut.clock.step()
      cycles += 1
    }
    assert(index == 64, s"received only $index MGARD prolongation samples")
    dut.io.out.ready.poke(true.B)
  }

  behavior of "MgardFp32ProlongationSchedule64"

  it should "cover each noncoarse hierarchy position exactly once" in {
    assert(Operations.size == 62)
    (1 until Shapes.size).foreach { level =>
      val expectedOriginal = indices(level).filterNot(indices(level - 1).contains)
      val observedOriginal = Operations.filter(_.level == level).map {
        operation => MgardFp32HierarchyProfile64.AddressOrder(
          operation.targetAddress)
      }
      assert(observedOriginal == expectedOriginal)
    }
  }

  behavior of "MgardFp32ProlongationLevel64"

  it should "match the ordered reference expression at all six levels" in {
    val input = (0 until 64).map(index =>
      bits((index.toFloat * 0.1875F - 2.75F).toFloat))
    test(new MgardFp32ProlongationLevel64) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      for (level <- 1 to 6) {
        configure(dut, level)
        sendFrame(dut, input)
        receiveFrame(dut, expected(input, level), stall = level == 6)
      }
    }
  }

  it should "reject an invalid level and a malformed frame" in {
    test(new MgardFp32ProlongationLevel64) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.cfg.bits.level.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, 1)
      dut.io.in.bits.samples(0).poke(bits(1.0F).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
