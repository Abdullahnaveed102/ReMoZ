/*
 * ReMoZ | szp | SzpFp32MultiBlockCodecSpec
 *
 * - Emit exact upstream bytes across one full and one partial delta block.
 * - Reconstruct exact upstream words across both delta blocks.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Exact full-plus-partial block regression independently pinned to upstream SZp. */
class SzpFp32MultiBlockCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val SampleCount = 66
  private val Samples = Vector.tabulate(SampleCount) { index =>
    BigInt(java.lang.Float.floatToRawIntBits(
      ((index % 17) - 8).toFloat * 0.0625f) & 0xffffffffL)
  }
  private val Payload =
    "3c23d70a0000000000000000ceffffff0700008000400020000e183060e183060c183070c18307c81c3060c1c3060c183060e183060f903860c183860c183060c1c3060c1f2070c183070c183060c183860300c0"
      .grouped(2).map(Integer.parseInt(_, 16)).toVector
  private val ReconstructedCycle = Vector(
    "bf000000", "bedc28f5", "bebd70a4", "be9eb852", "be800000",
    "be3851eb", "bdf5c28f", "bd75c28f", "00000000", "3d75c28f",
    "3df5c28f", "3e3851eb", "3e800000", "3e9eb852", "3ebd70a4",
    "3edc28f5", "3f000000").map(BigInt(_, 16))
  private val Reconstructed = Vector.tabulate(SampleCount) { index =>
    ReconstructedCycle(index % ReconstructedCycle.length)
  }

  private def configureCompressor(dut: SzpFp32Compressor): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(1.U)
    dut.io.cfg.bits.frame.frameId.poke(41.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(SampleCount.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(SampleCount.U)
    dut.io.cfg.bits.frame.elementBits.poke(32.U)
    dut.io.cfg.bits.frame.signedData.poke(false.B)
    dut.io.cfg.bits.frame.flags.poke(0.U)
    dut.io.cfg.bits.errorBoundBits.poke(BigInt("3c23d70a", 16).U)
  }

  behavior of "selected upstream SZp FP32 multi-block codec"

  it should "emit exact upstream bytes across one full and one partial delta block" in {
    test(new SzpFp32Compressor(maxFrameSamples = 128, outBytes = 1))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()
      configureCompressor(dut)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      Samples.indices.foreach { index =>
        dut.io.in.bits.samples(0).poke(Samples(index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == Samples.length).B)
        dut.io.in.valid.poke(true.B)
        var wait = 0
        while (!dut.io.in.ready.peek().litToBoolean && wait < 2000) {
          dut.clock.step(); wait += 1
        }
        assert(wait < 2000, s"input $index timed out")
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      var ended = false
      while (!ended && cycles < 30000) {
        val ready = cycles % 7 != 3
        dut.io.out.ready.poke(ready.B)
        if (ready && dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
          ended = dut.io.out.bits.frameEnd.peek().litToBoolean
        }
        dut.clock.step(); cycles += 1
      }
      assert(ended)
      assert(observed.toVector == Payload)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.blockCount.expect(2.U)
      dut.io.result.bits.outputBytes(0).expect(Payload.length.U)
    }
  }

  it should "reconstruct exact upstream words across both delta blocks" in {
    test(new SzpFp32Decompressor(maxFrameSamples = 128, inBytes = 1))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.contractVersion.poke(1.U)
      dut.io.cfg.bits.frameId.poke(41.U)
      dut.io.cfg.bits.inputCountKnown.poke(true.B)
      dut.io.cfg.bits.inputItemCount.poke(Payload.length.U)
      dut.io.cfg.bits.sourceCountKnown.poke(true.B)
      dut.io.cfg.bits.sourceItemCount.poke(SampleCount.U)
      dut.io.cfg.bits.elementBits.poke(32.U)
      dut.io.cfg.bits.signedData.poke(false.B)
      dut.io.cfg.bits.flags.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      Payload.indices.foreach { index =>
        dut.io.in.bits.data.poke(Payload(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == Payload.length).B)
        dut.io.in.valid.poke(true.B)
        var wait = 0
        while (!dut.io.in.ready.peek().litToBoolean && wait < 2000) {
          dut.clock.step(); wait += 1
        }
        assert(wait < 2000, s"byte $index timed out")
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      val observed = ArrayBuffer.empty[BigInt]
      var cycles = 0
      while (observed.length < SampleCount && cycles < 30000) {
        val ready = cycles % 5 != 1
        dut.io.out.ready.poke(ready.B)
        if (ready && dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect((observed.length + 1 == SampleCount).B)
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.clock.step(); cycles += 1
      }
      assert(observed.toVector == Reconstructed)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputItems(0).expect(SampleCount.U)
      dut.io.result.bits.blockCount.expect(2.U)
    }
  }
}
