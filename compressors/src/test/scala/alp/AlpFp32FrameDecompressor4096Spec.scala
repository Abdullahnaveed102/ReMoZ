/*
 * ReMoZ | alp | AlpFp32FrameDecompressor4096Spec
 *
 * - Recover the exact decimal ALP1 frame under input/output stalls.
 * - Reject an early external frame end before any sample leaks.
 */

package modularhwcomp.pipelines.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32FrameDecompressor4096Spec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "AlpFp32FrameDecompressor4096"

  private def values: Vector[Int] =
    Vector.tabulate(4096) { index =>
      java.lang.Float.floatToRawIntBits(
        ((index % 101 - 50).toDouble / 10.0).toFloat)
    }

  private def packLsb(values: Vector[Int], width: Int): Vector[Int] = {
    val mask = (1L << width) - 1L
    val out = Vector.newBuilder[Int]
    var buffer = 0L
    var bits = 0
    values.foreach { value =>
      buffer |= (value.toLong & mask) << bits
      bits += width
      while (bits >= 8) {
        out += (buffer & 0xffL).toInt
        buffer >>>= 8
        bits -= 8
      }
    }
    if (bits != 0) out += (buffer & 0xffL).toInt
    out.result()
  }

  private def bytes: Vector[Int] = {
    val frameHeader = Vector(
      0x41, 0x4c, 0x50, 0x31,
      1, 0, 0, 0,
      0x00, 0x10, 0x00, 0x00,
      0x04, 0x00, 0x00, 0x00)
    val vectorHeader =
      Vector(7, 8, 7, 0, 0xce, 0xff, 0xff, 0xff, 0, 0)
    val records = Vector.tabulate(4) { vectorIndex =>
      val deltas = Vector.tabulate(1024) { index =>
        (vectorIndex * 1024 + index) % 101
      }
      vectorHeader ++ packLsb(deltas, 7)
    }
    frameHeader ++ records.flatten
  }

  private def issueConfig(
      dut: AlpFp32FrameDecompressor4096,
      byteCount: Int): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(92.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(byteCount.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(4096.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  it should "recover the exact decimal ALP1 frame under input/output stalls" in {
    test(new AlpFp32FrameDecompressor4096)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      val payload = bytes
      val expected = values
      // Reset a partially consumed header, then decode the exact legal frame
      // on the same instance to prove no parser state crosses the reset epoch.
      issueConfig(dut, payload.size)
      dut.io.in.bits.data.poke(payload.head.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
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
      issueConfig(dut, payload.size)

      var inputPosition = 0
      var outputPosition = 0
      var cycle = 0
      while (!dut.io.result.valid.peek().litToBoolean) {
        val offer = inputPosition < payload.size && cycle % 7 != 2
        dut.io.in.valid.poke(offer.B)
        if (inputPosition < payload.size) {
          dut.io.in.bits.data.poke(payload(inputPosition).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (inputPosition == payload.size - 1).B)
        }

        val ready = cycle % 11 != 5
        dut.io.out.ready.poke(ready.B)
        val inputTake =
          offer && dut.io.in.ready.peek().litToBoolean
        val outputTake =
          ready && dut.io.out.valid.peek().litToBoolean
        if (outputTake) {
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.samples(0).expect(
            (expected(outputPosition).toLong & 0xffffffffL).U)
          dut.io.out.bits.frameStart.expect((outputPosition == 0).B)
          dut.io.out.bits.frameEnd.expect((outputPosition == 4095).B)
        }
        dut.clock.step()
        if (inputTake) inputPosition += 1
        if (outputTake) outputPosition += 1
        cycle += 1
        assert(cycle < 3000000)
      }

      inputPosition shouldBe payload.size
      outputPosition shouldBe 4096
      dut.io.result.bits.frameId.expect(92.U)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(payload.size.U)
      dut.io.result.bits.outputItems(0).expect(4096.U)
      dut.io.result.bits.outputBytes(0).expect(16384.U)
      dut.io.result.bits.blockCount.expect(4.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject an early external frame end before any sample leaks" in {
    test(new AlpFp32FrameDecompressor4096)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      val payload = bytes
      issueConfig(dut, payload.size)
      dut.io.in.bits.data.poke(payload.head.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.result.bits.inputItems.expect(1.U)
      dut.io.result.bits.outputItems(0).expect(0.U)
      dut.io.out.valid.expect(false.B)
    }
  }
}
