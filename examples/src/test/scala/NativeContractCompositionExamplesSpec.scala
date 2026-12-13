/*
 * ReMoZ | experiments | NativeContractCompositionExamplesSpec
 *
 * - Preserve FP32 stored bits, active lanes, markers and stalls.
 * - Round-trip unsigned and signed packed delta blocks exactly.
 */

package modularhwcomp.experiments

import chisel3._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** End-to-end checks for the three implementation-owned contract examples. */
class NativeContractCompositionExamplesSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "native contract composition examples"

  it should "preserve FP32 stored bits, active lanes, markers and stalls" in {
    test(new NativeFloatingSortableKeyRoundTrip(
      ScalarFormat.binary32, lanes = 4)) { dut =>
      val beats = Vector(
        (Vector[BigInt](0, BigInt("80000000", 16), BigInt("7fc12345", 16),
          BigInt("ff800000", 16)), true, false),
        (Vector[BigInt](BigInt("00000001", 16)), false, false),
        (Vector[BigInt](BigInt("3f800000", 16), BigInt("bf800000", 16)),
          false, true)
      )
      val random = new Random(0x4e435046L)
      var sent = 0
      var received = 0
      var holding = false
      var cycles = 0
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (received < beats.size && cycles < 500) {
        if (!holding && sent < beats.size && random.nextBoolean()) holding = true
        val (values, start, end) = beats.lift(sent).getOrElse(
          (Vector(BigInt(0)), false, false))
        dut.io.in.valid.poke(holding.B)
        dut.io.in.bits.nSamples.poke(values.size.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        for (lane <- 0 until 4)
          dut.io.in.bits.samples(lane).poke(
            values.lift(lane).getOrElse(BigInt(0)).U)

        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        val inputFire = holding && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          val (expected, expectedStart, expectedEnd) = beats(received)
          dut.io.out.bits.nSamples.expect(expected.size.U)
          dut.io.out.bits.frameStart.expect(expectedStart.B)
          dut.io.out.bits.frameEnd.expect(expectedEnd.B)
          for (lane <- 0 until 4)
            dut.io.out.bits.samples(lane).expect(
              expected.lift(lane).getOrElse(BigInt(0)).U)
          if (ready) received += 1
        }
        dut.clock.step()
        if (inputFire) {
          sent += 1
          holding = false
        }
        cycles += 1
      }
      assert(cycles < 500 && sent == beats.size && received == beats.size)
    }
  }

  private def exercisePackedDelta(
      format: ScalarFormat.IntegerFormat,
      values: Vector[BigInt]
  ): Unit = {
    val maxBlockSize = 16
    test(new NativePackedBlockDeltaRoundTrip(format, maxBlockSize)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.tag.frameId.poke(0x1234.U)
      dut.io.in.bits.tag.blockIndex.poke(7.U)
      dut.io.in.bits.tag.itemCount.poke(values.size.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (lane <- 0 until maxBlockSize)
        dut.io.in.bits.samples(lane).poke(
          values.lift(lane).getOrElse(BigInt(0)).U)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 2000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 2000)
      dut.io.out.bits.tag.frameId.expect(0x1234.U)
      dut.io.out.bits.tag.blockIndex.expect(7.U)
      dut.io.out.bits.tag.itemCount.expect(values.size.U)
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      for (lane <- 0 until maxBlockSize)
        dut.io.out.bits.samples(lane).expect(
          values.lift(lane).getOrElse(BigInt(0)).U)

      // The reserved output and metadata must be stable under backpressure.
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.tag.frameId.expect(0x1234.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "round-trip unsigned and signed packed delta blocks exactly" in {
    exercisePackedDelta(
      ScalarFormat.UInt(16),
      Vector[BigInt](0, 65535, 2, 60000, 17, 17, 4096, 3))
    exercisePackedDelta(
      ScalarFormat.SInt(16),
      Vector[BigInt](0, 0xffff, 0x7fff, 0x8000, 1, 0xfffe, 1234, 0xfb2e))
  }

  it should "materialize and reconstruct LSB words with documented normalization" in {
    test(new NativeLsbStorageNormalization) { dut =>
      val words = Vector(
        (BigInt("0706050403020100", 16), 64, true, false),
        (BigInt("00000000000a0908", 16), 20, false, true)
      )
      val expected = Vector(
        (words(0)._1, true, false),
        (words(1)._1, false, true)
      )
      var sent = 0
      var received = 0
      var cycles = 0
      var holding = false
      val random = new Random(0x4c53424eL)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (received < expected.size && cycles < 1000) {
        if (!holding && sent < words.size && random.nextInt(3) != 0) holding = true
        val (word, validBits, start, end) = words.lift(sent).getOrElse(
          (BigInt(0), 64, false, false))
        dut.io.in.valid.poke(holding.B)
        dut.io.in.bits.data.poke(word.U)
        dut.io.in.bits.validBits.poke(validBits.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        dut.io.serializerError.valid.expect(false.B)
        dut.io.parserError.valid.expect(false.B)
        val inputFire = holding && dut.io.in.ready.peek().litToBoolean

        if (dut.io.out.valid.peek().litToBoolean) {
          val (expectedWord, expectedStart, expectedEnd) = expected(received)
          dut.io.out.bits.data.expect(expectedWord.U)
          dut.io.out.bits.validBits.expect(64.U)
          dut.io.out.bits.frameStart.expect(expectedStart.B)
          dut.io.out.bits.frameEnd.expect(expectedEnd.B)
          if (ready) received += 1
        }
        dut.clock.step()
        if (inputFire) {
          sent += 1
          holding = false
        }
        cycles += 1
      }
      assert(cycles < 1000 && sent == words.size && received == expected.size)
    }
  }
}
