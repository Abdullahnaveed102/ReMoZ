/*
 * ReMoZ | sperr | SperrSyntheticTileSpec
 *
 * Check a 16 × 16 tile under independent stalls.
 * - Preserve the pointwise bound for a synthetic tile under stalls.
 */

package modularhwcomp.pipelines.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable.ArrayBuffer

/** Decode the bytes the encoder actually emitted. No upstream test data is needed. */
class SperrSyntheticTileSpec extends AnyFlatSpec with ChiselScalatestTester {
  "SPERR" should "preserve the pointwise bound for a synthetic tile under stalls" in {
    // The power-of-two denominator keeps each input exact in binary32.
    val source = Vector.tabulate(256) { i =>
      val x = i % 16
      val y = i / 16
      ((x * x + 2 * y - 32) / 64.0).toFloat
    }
    val tolerance = 0.01
    val bytes = ArrayBuffer.empty[Int]
    test(new SperrFp32PweCompressor256).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(3000000)
      val io = dut.io
      io.in.valid.poke(false.B)
      io.result.ready.poke(false.B)
      io.out.ready.poke(false.B)
      io.cfg.bits.frameId.poke(1.U)
      io.cfg.bits.pweBits.poke(java.lang.Double.doubleToRawLongBits(tolerance).U)
      io.cfg.valid.poke(true.B)
      while (!io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      io.cfg.valid.poke(false.B)
      for ((value,i) <- source.zipWithIndex) {
        io.in.bits.samples(0).poke((java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL).U)
        io.in.bits.nSamples.poke(1.U)
        io.in.bits.frameStart.poke((i == 0).B)
        io.in.bits.frameEnd.poke((i == 255).B)
        io.in.valid.poke(true.B)
        while (!io.in.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
      }
      io.in.valid.poke(false.B)
      var last = false
      var cycle = 0
      while (!io.result.valid.peekBoolean()) {
        val ready = cycle % 11 != 2
        io.out.ready.poke(ready.B)
        if (ready && io.out.valid.peekBoolean()) {
          assert(!last)
          io.out.bits.frameStart.expect(bytes.isEmpty.B)
          io.out.bits.nBytes.expect(1.U)
          bytes += io.out.bits.data.peek().litValue.toInt
          last = io.out.bits.frameEnd.peekBoolean()
        }
        dut.clock.step()
        cycle += 1
      }
      io.result.bits.status.expect(StreamStatus.Success)
      io.result.bits.outputBytes(0).expect(bytes.size.U)
      assert(last && bytes.nonEmpty)
    }

    test(new SperrFp32PweDecompressor256).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(3000000)
      val io = dut.io
      io.in.valid.poke(false.B)
      io.result.ready.poke(false.B)
      io.out.ready.poke(false.B)
      io.cfg.bits.frameId.poke(2.U)
      io.cfg.bits.inputBytes.poke(bytes.size.U)
      io.cfg.valid.poke(true.B)
      while (!io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      io.cfg.valid.poke(false.B)
      var in = 0
      var out = 0
      var cycle = 0
      while (!io.result.valid.peekBoolean()) {
        val present = in < bytes.size
        io.in.valid.poke(present.B)
        if (present) {
          io.in.bits.data.poke(bytes(in).U)
          io.in.bits.nBytes.poke(1.U)
          io.in.bits.frameStart.poke((in == 0).B)
          io.in.bits.frameEnd.poke((in == bytes.size-1).B)
        }
        // Use a different stall period from the encoder to decouple the two schedules.
        val ready = cycle % 7 != 3
        io.out.ready.poke(ready.B)
        if (present && io.in.ready.peekBoolean()) in += 1
        if (ready && io.out.valid.peekBoolean()) {
          io.out.bits.nSamples.expect(1.U)
          io.out.bits.frameStart.expect((out == 0).B)
          io.out.bits.frameEnd.expect((out == 255).B)
          val restored = java.lang.Float.intBitsToFloat(io.out.bits.samples(0).peek().litValue.toInt)
          assert(math.abs(source(out).toDouble - restored.toDouble) <= tolerance, s"sample $out")
          out += 1
        }
        dut.clock.step()
        cycle += 1
      }
      io.result.bits.status.expect(StreamStatus.Success)
      assert(in == bytes.size && out == 256)
    }
  }
}
