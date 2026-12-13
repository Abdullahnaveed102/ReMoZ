/*
 * ReMoZ | szp | SzpFp32ArithmeticSpec
 *
 * - Match the retained upstream indices under output stalls.
 * - Reject a zero bound and a non-finite sample.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Bit-exact arithmetic tests for the selected upstream SZp FP32 profile. */
class SzpFp32ArithmeticSpec extends AnyFlatSpec with ChiselScalatestTester {
  private val Mask32 = (BigInt(1) << 32) - 1
  private val Bound001 = BigInt("3a83126f", 16)
  private val Samples = Seq(
    "00000000", "3dcccccd", "bfa00000", "40600000",
    "42c80000", "c2c80000", "3727c5ac", "40000000"
  ).map(BigInt(_, 16))
  private val Indices = Seq(0, 99, -1249, 3499, 99999, -99999, 0, 1999)
  private val Reconstructed = Seq(
    "00000000", "3dcac084", "bf9fdf3c", "405fef9e",
    "42c7ff7e", "c2c7ff7e", "00000000", "3fffdf3c"
  ).map(BigInt(_, 16))

  private def initialize(dut: SzpFp32Quantizer): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
  }

  private def configure(
      dut: SzpFp32Quantizer,
      bound: BigInt = Bound001,
      frameId: Int = 31): Unit = {
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 400) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 400, "quantizer configuration did not recover")
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.errorBoundBits.poke(bound.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
    // Disabled ports may change without changing the captured frame bound.
    dut.io.cfg.bits.errorBoundBits.poke(BigInt("3f800000", 16).U)
  }

  private def offer(
      dut: SzpFp32Quantizer,
      bits: BigInt,
      frameStart: Boolean = true,
      frameEnd: Boolean = true): Unit = {
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 400) {
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 400, "quantizer did not accept a sample")
    dut.io.in.bits.samples(0).poke(bits.U)
    dut.io.in.bits.nSamples.poke(1.U)
    dut.io.in.bits.frameStart.poke(frameStart.B)
    dut.io.in.bits.frameEnd.poke(frameEnd.B)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    // The guard must use the stored original word and markers, not live input.
    dut.io.in.bits.samples(0).poke(BigInt("7f800000", 16).U)
    dut.io.in.bits.frameStart.poke((!frameStart).B)
    dut.io.in.bits.frameEnd.poke((!frameEnd).B)
  }

  private def expectIndex(
      dut: SzpFp32Quantizer,
      index: Int,
      frameStart: Boolean = true,
      frameEnd: Boolean = true): Unit = {
    dut.io.out.ready.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 400) {
      dut.io.error.valid.expect(false.B)
      dut.io.in.ready.expect(false.B)
      dut.io.cfg.ready.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 400, "proof-gated index was not produced")
    for (_ <- 0 until 5) {
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.codes(0).expect((BigInt(index) & Mask32).U)
      dut.io.out.bits.nCodes.expect(1.U)
      dut.io.out.bits.frameStart.expect(frameStart.B)
      dut.io.out.bits.frameEnd.expect(frameEnd.B)
      dut.io.error.valid.expect(false.B)
      dut.io.in.ready.expect(false.B)
      dut.io.cfg.ready.expect(false.B)
      dut.clock.step()
    }
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
  }

  private def expectRejected(
      dut: SzpFp32Quantizer,
      status: StreamStatus.Type = StreamStatus.ErrorBoundViolation): Unit = {
    var cycles = 0
    while (!dut.io.error.valid.peek().litToBoolean && cycles < 400) {
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(false.B)
      // Exercise downstream ready independently of the eventual error pulse.
      dut.io.out.ready.poke((cycles % 3 != 1).B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 400, "unsafe arithmetic did not produce a terminal error")
    dut.io.error.bits.expect(status)
    dut.io.out.valid.expect(false.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
    for (_ <- 0 until 3) {
      dut.io.cfg.ready.expect(true.B)
      dut.io.in.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
    }
  }

  behavior of "SzpFp32Quantizer"

  it should "match the retained upstream indices under output stalls" in {
    test(new SzpFp32Quantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(11.U)
      dut.io.cfg.bits.errorBoundBits.poke(Bound001.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val observed = ArrayBuffer.empty[BigInt]
      Samples.indices.foreach { index =>
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.samples(0).poke(Samples(index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == Samples.length).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 400) {
          dut.io.out.ready.poke((cycles % 3 != 0).B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 400, s"quantizer timed out on sample $index")
        dut.io.out.bits.nCodes.expect(1.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index + 1 == Samples.length).B)
        val held = dut.io.out.bits.codes(0).peek().litValue
        dut.io.out.ready.poke(false.B)
        dut.clock.step(2)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.codes(0).expect(held.U)
        observed += held
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
      }
      assert(observed.toSeq == Indices.map(BigInt(_) & Mask32))
      dut.io.error.valid.expect(false.B)
    }
  }

  for (singleStage <- Seq(false, true)) {
    val architecture = if (singleStage) "single-stage" else "iterative"

    it should s"round the reciprocal in binary32 before widening with $architecture conversion" in {
      test(new SzpFp32Quantizer(useSingleStageInt32Converter = singleStage)) { dut =>
        initialize(dut)
        configure(dut)
        // For E=0x3a83126f the binary32 reciprocal is 0x4479ffff.
        // Widening E and dividing in binary64 instead yields different q.
        // Each accepted reconstruction here has exact error E, including signs.
        val words = Seq("3a83126f", "3b03126f", "ba83126f", "bb03126f")
          .map(BigInt(_, 16))
        val expected = Seq(0, 1, 0, -1)
        words.indices.foreach { i =>
          val first = i == 0
          val last = i + 1 == words.length
          offer(dut, words(i), frameStart = first, frameEnd = last)
          expectIndex(dut, expected(i), frameStart = first, frameEnd = last)
        }
        // A reciprocal that rounds upward separates the other direction:
        // binary32(1/binary32(0.1)) is exactly 10, so q(0.5) is exactly 5.
        configure(dut, bound = BigInt("3dcccccd", 16), frameId = 32)
        offer(dut, BigInt("3f000000", 16))
        expectIndex(dut, 5)
      }
    }

    it should s"reject exact-bound violations and recover with $architecture conversion" in {
      test(new SzpFp32Quantizer(useSingleStageInt32Converter = singleStage)) { dut =>
        initialize(dut)
        val rejected = Seq(
          "4934c87e", // 740487.875: final binary32 reconstruction error is 0.0625.
          "3be56042", // 0.007: exact error exceeds E by only 2^-33.
          "3b83126f"  // 4E: upstream q=3, but final rounding violates exact E.
        ).map(BigInt(_, 16))
        rejected.zipWithIndex.foreach { case (bits, index) =>
          configure(dut, frameId = 40 + 2 * index)
          offer(dut, bits)
          expectRejected(dut)
          // No reset between the rejected frame and this exact-bound success.
          configure(dut, frameId = 41 + 2 * index)
          offer(dut, Bound001)
          expectIndex(dut, 0)
        }
      }
    }

    it should s"reject middle and final samples without leaking an index with $architecture conversion" in {
      test(new SzpFp32Quantizer(useSingleStageInt32Converter = singleStage)) { dut =>
        initialize(dut)
        Seq(false, true).zipWithIndex.foreach { case (last, index) =>
          configure(dut, frameId = 50 + index)
          offer(dut, BigInt(0), frameStart = true, frameEnd = false)
          expectIndex(dut, 0, frameStart = true, frameEnd = false)
          offer(dut, BigInt("3be56042", 16), frameStart = false, frameEnd = last)
          expectRejected(dut)
        }
        configure(dut, frameId = 52)
        offer(dut, BigInt("bb03126f", 16))
        expectIndex(dut, -1)
      }
    }

    it should s"reject reciprocal overflow before accepting input with $architecture conversion" in {
      test(new SzpFp32Quantizer(useSingleStageInt32Converter = singleStage)) { dut =>
        initialize(dut)
        configure(dut, bound = BigInt(1), frameId = 60)
        expectRejected(dut, StreamStatus.ArithmeticOverflow)
        configure(dut, frameId = 61)
        offer(dut, BigInt(0))
        expectIndex(dut, 0)
      }
    }
  }

  it should "reject a zero bound and a non-finite sample" in {
    test(new SzpFp32Quantizer) { dut =>
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.frameId.poke(0.U)
      dut.io.cfg.bits.errorBoundBits.poke(0.U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.cfg.bits.errorBoundBits.poke(Bound001.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.in.bits.samples(0).poke(BigInt("7f800000", 16).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var sawError = false
      for (_ <- 0 until 20) {
        sawError ||= dut.io.error.valid.peek().litToBoolean
        dut.clock.step()
      }
      assert(sawError, "non-finite sample must be rejected")
      dut.io.out.valid.expect(false.B)
    }
  }

  behavior of "SzpFp32Dequantizer"

  it should "match upstream int32-to-FP32 reconstruction under stalls" in {
    test(new SzpFp32Dequantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(12.U)
      dut.io.cfg.bits.errorBoundBits.poke(Bound001.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val observed = ArrayBuffer.empty[BigInt]
      Indices.indices.foreach { index =>
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.codes(0).poke((BigInt(Indices(index)) & Mask32).U)
        dut.io.in.bits.nCodes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == Indices.length).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
          dut.io.out.ready.poke((cycles % 2 == 0).B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 100, s"dequantizer timed out on code $index")
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index + 1 == Indices.length).B)
        val held = dut.io.out.bits.samples(0).peek().litValue
        dut.io.out.ready.poke(false.B)
        dut.clock.step()
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.samples(0).expect(held.U)
        observed += held
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
      }
      assert(observed.toSeq == Reconstructed)
      dut.io.error.valid.expect(false.B)
    }
  }
}
