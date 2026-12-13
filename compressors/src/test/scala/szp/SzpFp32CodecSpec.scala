/*
 * ReMoZ | szp | SzpFp32CodecSpec
 *
 * - Emit the exact upstream byte stream under output stalls.
 * - Reconstruct exact upstream FP32 stored words under stalls.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Whole-codec bit/byte checks against the pinned upstream SZp FP32 profile. */
class SzpFp32CodecSpec extends AnyFlatSpec with ChiselScalatestTester {
  private val Samples = Vector(
    "00000000", "3dcccccd", "bfa00000", "40600000",
    "42c80000", "c2c80000", "3727c5ac", "40000000"
  ).map(BigInt(_, 16))
  private val UpstreamBytes = Vector(
    0x3a, 0x83, 0x12, 0x6f,
    0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x00, 0x00, 0x00, 0x00,
    0x12, 0x48, 0x18, 0x00, 0x51, 0x01, 0xa3, 0x04,
    0x3d, 0x5e, 0x4f, 0xc3, 0xa7, 0x61, 0xf3, 0x01,
    0xc0, 0xbc)
  private val Reconstructed = Vector(
    "00000000", "3dcac084", "bf9fdf3c", "405fef9e",
    "42c7ff7e", "c2c7ff7e", "00000000", "3fffdf3c"
  ).map(BigInt(_, 16))

  behavior of "SzpFp32Compressor"

  it should "emit the exact upstream byte stream under output stalls" in {
    test(new SzpFp32Compressor(maxFrameSamples = 64, outBytes = 1))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frame.contractVersion.poke(1.U)
      dut.io.cfg.bits.frame.frameId.poke(121.U)
      dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.inputItemCount.poke(Samples.length.U)
      dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.sourceItemCount.poke(Samples.length.U)
      dut.io.cfg.bits.frame.elementBits.poke(32.U)
      dut.io.cfg.bits.frame.signedData.poke(false.B)
      dut.io.cfg.bits.frame.flags.poke(0.U)
      dut.io.cfg.bits.errorBoundBits.poke(BigInt("3a83126f", 16).U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.samples(0).poke(Samples.head.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frame.contractVersion.poke(1.U)
      dut.io.cfg.bits.frame.frameId.poke(21.U)
      dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.inputItemCount.poke(Samples.length.U)
      dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.sourceItemCount.poke(Samples.length.U)
      dut.io.cfg.bits.frame.elementBits.poke(32.U)
      dut.io.cfg.bits.frame.signedData.poke(false.B)
      dut.io.cfg.bits.frame.flags.poke(0.U)
      dut.io.cfg.bits.errorBoundBits.poke(BigInt("3a83126f", 16).U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      Samples.indices.foreach { index =>
        dut.io.in.bits.samples(0).poke(Samples(index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == Samples.length).B)
        dut.io.in.valid.poke(true.B)
        var cycles = 0
        while (!dut.io.in.ready.peek().litToBoolean && cycles < 1000) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 1000, s"SZp FP32 input $index timed out")
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      var ended = false
      while (!ended && cycles < 10000) {
        val ready = cycles % 5 != 2
        dut.io.out.ready.poke(ready.B)
        if (ready && dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
          ended = dut.io.out.bits.frameEnd.peek().litToBoolean
        }
        dut.clock.step()
        cycles += 1
      }
      assert(ended, "upstream SZp FP32 compressor did not terminate")
      assert(observed.toVector == UpstreamBytes)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(Samples.length.U)
      dut.io.result.bits.outputBytes(0).expect(UpstreamBytes.length.U)
      dut.io.result.bits.blockCount.expect(1.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  behavior of "SzpFp32Decompressor"

  it should "reconstruct exact upstream FP32 stored words under stalls" in {
    test(new SzpFp32Decompressor(maxFrameSamples = 64, inBytes = 1))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      // A corrupt format identity must terminate with no sample leakage. The
      // legal upstream stream immediately following it proves error recovery
      // and that no header/parser state survives into the next frame.
      dut.io.cfg.bits.contractVersion.poke(1.U)
      dut.io.cfg.bits.frameId.poke(120.U)
      dut.io.cfg.bits.inputCountKnown.poke(true.B)
      dut.io.cfg.bits.inputItemCount.poke(UpstreamBytes.length.U)
      dut.io.cfg.bits.sourceCountKnown.poke(true.B)
      dut.io.cfg.bits.sourceItemCount.poke(Samples.length.U)
      dut.io.cfg.bits.elementBits.poke(32.U)
      dut.io.cfg.bits.signedData.poke(false.B)
      dut.io.cfg.bits.flags.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val corrupt = UpstreamBytes.updated(4, 1).take(5)
      corrupt.indices.foreach { index =>
        dut.io.in.bits.data.poke(corrupt(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      var malformedCycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && malformedCycles < 1000) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        malformedCycles += 1
      }
      assert(malformedCycles < 1000, "corrupt SZp header was not rejected")
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.result.bits.outputItems(0).expect(0.U)
      dut.io.out.valid.expect(false.B)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()

      dut.io.cfg.bits.contractVersion.poke(1.U)
      dut.io.cfg.bits.frameId.poke(21.U)
      dut.io.cfg.bits.inputCountKnown.poke(true.B)
      dut.io.cfg.bits.inputItemCount.poke(UpstreamBytes.length.U)
      dut.io.cfg.bits.sourceCountKnown.poke(true.B)
      dut.io.cfg.bits.sourceItemCount.poke(Samples.length.U)
      dut.io.cfg.bits.elementBits.poke(32.U)
      dut.io.cfg.bits.signedData.poke(false.B)
      dut.io.cfg.bits.flags.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      UpstreamBytes.indices.foreach { index =>
        dut.io.in.bits.data.poke(UpstreamBytes(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == UpstreamBytes.length).B)
        dut.io.in.valid.poke(true.B)
        var cycles = 0
        while (!dut.io.in.ready.peek().litToBoolean && cycles < 2000) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 2000, s"SZp FP32 byte $index timed out")
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      val observed = ArrayBuffer.empty[BigInt]
      var cycles = 0
      while (observed.length < Reconstructed.length && cycles < 10000) {
        val ready = cycles % 4 != 1
        dut.io.out.ready.poke(ready.B)
        if (ready && dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.length + 1 == Reconstructed.length).B)
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toVector == Reconstructed)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(UpstreamBytes.length.U)
      dut.io.result.bits.outputItems(0).expect(Reconstructed.length.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
