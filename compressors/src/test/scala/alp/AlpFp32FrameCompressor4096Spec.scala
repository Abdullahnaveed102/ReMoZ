/*
 * ReMoZ | alp | AlpFp32FrameCompressor4096Spec
 *
 * - Match the software ALP1 decimal stream under input and output stalls.
 */

package modularhwcomp.pipelines.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32FrameCompressor4096Spec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "AlpFp32FrameCompressor4096"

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

  private def expectedBytes: Vector[Int] = {
    val frameHeader = Vector(
      0x41, 0x4c, 0x50, 0x31,
      1, 0, 0, 0,
      0x00, 0x10, 0x00, 0x00,
      0x04, 0x00, 0x00, 0x00)
    val vectorHeader =
      Vector(7, 8, 7, 0, 0xce, 0xff, 0xff, 0xff, 0, 0)
    val vectorRecords = Vector.tabulate(4) { vectorIndex =>
      val deltas = Vector.tabulate(1024) { index =>
        (vectorIndex * 1024 + index) % 101
      }
      vectorHeader ++ packLsb(deltas, 7)
    }
    frameHeader ++ vectorRecords.flatten
  }

  private def issueConfig(dut: AlpFp32FrameCompressor4096): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(91.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(4096.U)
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

  it should "match the software ALP1 decimal stream under input and output stalls" in {
    test(new AlpFp32FrameCompressor4096)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      // Abandon a started frame with architectural reset, then prove that the
      // same instance accepts and reproduces the complete selected profile.
      issueConfig(dut)
      dut.io.in.bits.samples(0).poke(
        (values.head.toLong & 0xffffffffL).U)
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
      issueConfig(dut)

      val input = values
      var inputPosition = 0
      var cycle = 0
      while (inputPosition < input.size) {
        val offer = cycle % 9 != 4
        dut.io.in.valid.poke(offer.B)
        dut.io.in.bits.samples(0).poke(
          (input(inputPosition).toLong & 0xffffffffL).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
        dut.io.in.bits.frameEnd.poke((inputPosition == 4095).B)
        val take = offer && dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (take) inputPosition += 1
        cycle += 1
        assert(cycle < 20000)
      }
      dut.io.in.valid.poke(false.B)

      val expected = expectedBytes
      val observed = Vector.newBuilder[Int]
      var outputPosition = 0
      while (!dut.io.result.valid.peek().litToBoolean) {
        val ready = cycle % 13 != 6
        dut.io.out.ready.poke(ready.B)
        val take = ready && dut.io.out.valid.peek().litToBoolean
        if (take) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect((outputPosition == 0).B)
          dut.io.out.bits.frameEnd.expect(
            (outputPosition == expected.size - 1).B)
        }
        dut.clock.step()
        if (take) outputPosition += 1
        cycle += 1
        assert(cycle < 2000000)
      }

      observed.result() shouldBe expected
      outputPosition shouldBe expected.size
      dut.io.result.bits.frameId.expect(91.U)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(4096.U)
      dut.io.result.bits.outputItems(0).expect(expected.size.U)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
      dut.io.result.bits.blockCount.expect(4.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
