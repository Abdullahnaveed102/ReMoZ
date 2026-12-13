/*
 * ReMoZ | szx | SzxFp32CompressorSpec
 *
 * - Emit the exact upstream all-constant byte stream.
 * - Emit the exact upstream nonconstant residual stream.
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Whole-forward checks against exact selected-profile SZx bytes. */
class SzxFp32CompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32Compressor"

  private def initialize(dut: SzxFp32Compressor): Unit = {
    // Exact stored-word proofs intentionally add bounded iterative arithmetic;
    // this suite drives whole frames and therefore needs a transaction-level,
    // rather than the chiseltest 1,000-idle-cycle, watchdog.
    dut.clock.setTimeout(10000)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def configure(
      dut: SzxFp32Compressor,
      samples: Int,
      errorBoundBits: Long = 0x3a83126fL
  ): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(1.U)
    dut.io.cfg.bits.frame.frameId.poke(41.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(samples.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(samples.U)
    dut.io.cfg.bits.frame.elementBits.poke(32.U)
    dut.io.cfg.bits.frame.signedData.poke(false.B)
    dut.io.cfg.bits.frame.flags.poke(0.U)
    dut.io.cfg.bits.errorBoundBits.poke(
      BigInt(errorBoundBits & 0xffffffffL).U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def pushSamples(
      dut: SzxFp32Compressor,
      words: Vector[Long]
  ): Unit = words.indices.foreach { index =>
    dut.io.in.bits.samples(0).poke(
      BigInt(words(index) & 0xffffffffL).U)
    dut.io.in.bits.nSamples.poke(1.U)
    dut.io.in.bits.frameStart.poke((index == 0).B)
    dut.io.in.bits.frameEnd.poke((index + 1 == words.length).B)
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 2000) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 2000,
      s"input $index timed out: busy=${dut.io.busy.peek().litToBoolean} " +
        s"resultValid=${dut.io.result.valid.peek().litToBoolean} " +
        s"resultStatus=${dut.io.result.bits.status.peek().litValue} " +
        s"errorValid=${dut.io.error.valid.peek().litToBoolean} " +
        s"errorStatus=${dut.io.error.bits.peek().litValue}")
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def collect(
      dut: SzxFp32Compressor,
      limit: Int = 100000
  ): Vector[Int] = {
    val bytes = ArrayBuffer.empty[Int]
    var cycles = 0
    var ended = false
    while (!ended && cycles < limit) {
      val ready = cycles % 7 != 2
      dut.io.out.ready.poke(ready.B)
      if (ready && dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(bytes.isEmpty.B)
        bytes += dut.io.out.bits.data.peek().litValue.toInt
        ended = dut.io.out.bits.frameEnd.peek().litToBoolean
      }
      dut.clock.step()
      cycles += 1
    }
    assert(ended, "whole SZx forward path did not terminate")
    bytes.toVector
  }

  it should "emit the exact upstream all-constant byte stream" in {
    test(new SzxFp32Compressor(128)) { dut =>
      initialize(dut)
      configure(dut, samples = 3)
      pushSamples(dut, Vector.fill(3)(0x3f800000L))
      val expected = Vector(
        1, 1, 1, 0, 128,
        0, 0, 0, 0, 0, 0, 0, 1,
        0x00,
        0x3f, 0x80, 0x00, 0x00)
      assert(collect(dut) == expected)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(3.U)
      dut.io.result.bits.outputBytes(0).expect(expected.length.U)
      dut.io.result.bits.blockCount.expect(1.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "emit the exact upstream nonconstant residual stream" in {
    test(new SzxFp32Compressor(128)) { dut =>
      initialize(dut)
      configure(dut, samples = 3)
      pushSamples(dut, Vector(
        0x3f800000L, 0x40000000L, 0x40400000L))
      val expected = Vector(
        0x01, 0x01, 0x01, 0x00, 0x80,
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x80,
        0x14, 0x40, 0x00, 0x00, 0x00,
        0x00,
        0x00, 0xf8, 0x0b, 0x00, 0x00, 0x00, 0x00, 0xf8, 0x03)
      assert(collect(dut) == expected)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputBytes(0).expect(expected.length.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "release and reuse the raw owner across exact mixed blocks" in {
    test(new SzxFp32Compressor(256)) { dut =>
      initialize(dut)
      configure(dut, samples = 130)
      pushSamples(dut,
        Vector.fill(128)(0x3f800000L) ++
          Vector(0x40000000L, 0x40400000L))
      val expected = Vector(
        0x01, 0x01, 0x01, 0x00, 0x80,
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01,
        0x40,
        0x3f, 0x80, 0x00, 0x00,
        0x13, 0x40, 0x20, 0x00, 0x00,
        0x00,
        0x00, 0xf8, 0x05, 0x00, 0xf8, 0x01)
      assert(collect(dut) == expected)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(130.U)
      dut.io.result.bits.outputBytes(0).expect(expected.length.U)
      dut.io.result.bits.blockCount.expect(2.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "match upstream bytes across sign exponent and magnitude changes" in {
    test(new SzxFp32Compressor(128)) { dut =>
      initialize(dut)
      configure(dut, samples = 8)
      pushSamples(dut, Vector(
        0x00000000L, 0x3dcccccdL, 0xbfa00000L, 0x40600000L,
        0x42c80000L, 0xc2c80000L, 0x3727c5acL, 0x40000000L))
      val expected = Vector(
        0x01, 0x01, 0x01, 0x00, 0x80,
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x80,
        0x1a, 0x00, 0x00, 0x00, 0x00,
        0xd0, 0x40,
        0x00, 0x33, 0x33, 0xf7, 0x00, 0x80, 0xfe, 0x02,
        0x00, 0x80, 0x01, 0x01, 0x00, 0x20, 0x0b, 0x00,
        0x20, 0x0b, 0x03, 0x16, 0x9f, 0xdc, 0x00, 0x00,
        0x00, 0x00, 0x01)
      assert(collect(dut) == expected)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputBytes(0).expect(expected.length.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject an unsupported error bound before accepting samples" in {
    test(new SzxFp32Compressor(128)) { dut =>
      initialize(dut)
      configure(dut, samples = 3, errorBoundBits = 0L)
      dut.io.in.ready.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
    }
  }

  it should "fail closed before emitting bytes on an exact-bound violation" in {
    test(new SzxFp32Compressor(128)) { dut =>
      initialize(dut)
      configure(dut, samples = 2, errorBoundBits = 0x3a83126fL)
      pushSamples(dut, Vector(0x80000001L, 0x3b03126fL))

      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 2000) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 2000, "strict-bound failure did not terminate")
      dut.io.result.bits.status.expect(StreamStatus.ErrorBoundViolation)
      dut.io.result.bits.outputBytes(0).expect(0.U)
      dut.clock.step(4)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.ErrorBoundViolation)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      // A rejected frame must not poison retained raw storage, the serializer,
      // or any child scheduler state used by the next legal transaction.
      configure(dut, samples = 1, errorBoundBits = 0x3a83126fL)
      pushSamples(dut, Vector(0x3f800000L))
      val expected = Vector(
        1, 1, 1, 0, 128,
        0, 0, 0, 0, 0, 0, 0, 1,
        0x00,
        0x3f, 0x80, 0x00, 0x00)
      assert(collect(dut) == expected)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "hold successful results, reuse cleanly, and recover from reset mid-frame" in {
    test(new SzxFp32Compressor(128)) { dut =>
      initialize(dut)
      val expected = Vector(
        1, 1, 1, 0, 128,
        0, 0, 0, 0, 0, 0, 0, 1,
        0x00,
        0x3f, 0x80, 0x00, 0x00)

      configure(dut, samples = 1)
      pushSamples(dut, Vector(0x3f800000L))
      assert(collect(dut) == expected)
      val heldInputItems = dut.io.result.bits.inputItems.peek().litValue
      val heldOutputItems = dut.io.result.bits.outputItems(0).peek().litValue
      val heldOutputBytes = dut.io.result.bits.outputBytes(0).peek().litValue
      val heldBlocks = dut.io.result.bits.blockCount.peek().litValue
      dut.clock.step(4)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(heldInputItems.U)
      dut.io.result.bits.outputItems(0).expect(heldOutputItems.U)
      dut.io.result.bits.outputBytes(0).expect(heldOutputBytes.U)
      dut.io.result.bits.blockCount.expect(heldBlocks.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, samples = 1)
      pushSamples(dut, Vector(0x3f800000L))
      assert(collect(dut) == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)

      // Abandon a partially captured frame through reset. No child owner,
      // pending proof, or serializer state may leak into the next frame.
      configure(dut, samples = 3)
      dut.io.in.bits.samples(0).poke(BigInt(0x3f800000L).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      var cycles = 0
      while (!dut.io.in.ready.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100, "partial pre-reset sample timed out")
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      initialize(dut)

      configure(dut, samples = 1)
      pushSamples(dut, Vector(0x3f800000L))
      assert(collect(dut) == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
