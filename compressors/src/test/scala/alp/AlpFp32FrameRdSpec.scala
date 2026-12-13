/*
 * ReMoZ | alp | AlpFp32FrameRdSpec
 *
 * - Match the pinned software ALP1 RD stream byte exactly.
 * - Recover every stored FP32 pattern from the ALP1 RD stream.
 */

package modularhwcomp.pipelines.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

private object AlpFp32FrameRdSpecData {
  val Values: Vector[Int] = Vector.tabulate(4096) { index =>
    val left = if (((index / 32) & 1) == 0) 126 else 127
    val right = (index * 7919 + 17) & ((1 << 23) - 1)
    (left << 23) | right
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

  val Bytes: Vector[Int] = {
    val frameHeader = Vector(
      0x41, 0x4c, 0x50, 0x31,
      1, 1, 0, 0,
      0x00, 0x10, 0x00, 0x00,
      0x04, 0x00, 0x00, 0x00,
      23, 1, 2, 0,
      126, 0, 127, 0) ++ Vector.fill(12)(0)
    val vectors = Vector.tabulate(4) { vectorIndex =>
      val base = vectorIndex * 1024
      val rightParts = Vector.tabulate(1024) { offset =>
        Values(base + offset) & ((1 << 23) - 1)
      }
      val dictionaryIndices = Vector.tabulate(1024) { offset =>
        if ((((base + offset) / 32) & 1) == 0) 0 else 1
      }
      Vector(0, 0) ++
        packLsb(rightParts, 23) ++
        packLsb(dictionaryIndices, 1)
    }
    frameHeader ++ vectors.flatten
  }

  def pokeCommand(
      dut: AlpFp32FrameCompressor4096,
      frameId: Int): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(4096.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(4096.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
  }

  def pokeCommand(
      dut: AlpFp32FrameDecompressor4096,
      frameId: Int): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(Bytes.size.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(4096.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
  }
}

class AlpFp32FrameCompressor4096RdSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  import AlpFp32FrameRdSpecData._

  behavior of "AlpFp32FrameCompressor4096 ALP-RD branch"

  it should "match the pinned software ALP1 RD stream byte exactly" in {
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

      pokeCommand(dut, 93)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var inputPosition = 0
      var outputPosition = 0
      var cycle = 0
      while (!dut.io.result.valid.peek().litToBoolean) {
        val offer = inputPosition < Values.size && cycle % 9 != 4
        dut.io.in.valid.poke(offer.B)
        if (inputPosition < Values.size) {
          dut.io.in.bits.samples(0).poke(
            (Values(inputPosition).toLong & 0xffffffffL).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
          dut.io.in.bits.frameEnd.poke((inputPosition == 4095).B)
        }
        val ready = cycle % 13 != 6
        dut.io.out.ready.poke(ready.B)
        val inputTake =
          offer && dut.io.in.ready.peek().litToBoolean
        val outputTake =
          ready && dut.io.out.valid.peek().litToBoolean
        if (outputTake) {
          dut.io.out.bits.data.expect(Bytes(outputPosition).U)
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect((outputPosition == 0).B)
          dut.io.out.bits.frameEnd.expect(
            (outputPosition == Bytes.size - 1).B)
        }
        dut.clock.step()
        if (inputTake) inputPosition += 1
        if (outputTake) outputPosition += 1
        cycle += 1
        assert(cycle < 2000000)
      }

      inputPosition shouldBe 4096
      outputPosition shouldBe Bytes.size
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(4096.U)
      dut.io.result.bits.outputItems(0).expect(Bytes.size.U)
      dut.io.result.bits.outputBytes(0).expect(Bytes.size.U)
      dut.io.result.bits.blockCount.expect(4.U)
    }
  }
}

class AlpFp32FrameDecompressor4096RdSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  import AlpFp32FrameRdSpecData._

  behavior of "AlpFp32FrameDecompressor4096 ALP-RD branch"

  it should "recover every stored FP32 pattern from the ALP1 RD stream" in {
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

      pokeCommand(dut, 94)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var inputPosition = 0
      var outputPosition = 0
      var cycle = 0
      while (!dut.io.result.valid.peek().litToBoolean) {
        val offer = inputPosition < Bytes.size && cycle % 7 != 3
        dut.io.in.valid.poke(offer.B)
        if (inputPosition < Bytes.size) {
          dut.io.in.bits.data.poke(Bytes(inputPosition).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (inputPosition == Bytes.size - 1).B)
        }
        val ready = cycle % 11 != 5
        dut.io.out.ready.poke(ready.B)
        val inputTake =
          offer && dut.io.in.ready.peek().litToBoolean
        val outputTake =
          ready && dut.io.out.valid.peek().litToBoolean
        if (outputTake) {
          dut.io.out.bits.samples(0).expect(
            (Values(outputPosition).toLong & 0xffffffffL).U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((outputPosition == 0).B)
          dut.io.out.bits.frameEnd.expect((outputPosition == 4095).B)
        }
        dut.clock.step()
        if (inputTake) inputPosition += 1
        if (outputTake) outputPosition += 1
        cycle += 1
        assert(cycle < 1000000)
      }

      inputPosition shouldBe Bytes.size
      outputPosition shouldBe 4096
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(Bytes.size.U)
      dut.io.result.bits.outputItems(0).expect(4096.U)
      dut.io.result.bits.outputBytes(0).expect(16384.U)
      dut.io.result.bits.blockCount.expect(4.U)
    }
  }
}
