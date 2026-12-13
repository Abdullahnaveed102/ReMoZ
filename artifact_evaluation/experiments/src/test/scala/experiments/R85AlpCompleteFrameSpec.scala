/*
 * ReMoZ | experiments | R85AlpCompleteFrameSpec
 *
 * Compare the decimal and stored-bit ALP paths.
 * - Check complete frames with input gaps and output stalls.
 */

package modularhwcomp.experiments

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.pipelines.alp.{AlpFp32FrameCompressor4096, AlpFp32FrameDecompressor4096}
import modularhwcomp.protocol.{FrameCommand, ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

private object R85AlpFrameFixtures {
  final case class Frame(id: String, words: Vector[BigInt], bytes: Vector[Int])
  private def bytes(path: String): Vector[Int] = Files.readAllBytes(Paths.get("..", path)).toVector.map(_ & 255)
  private def scientific(id: String, input: String, golden: String): Frame = {
    val raw = bytes(input)
    require(raw.size == 16384)
    val buffer = ByteBuffer.wrap(raw.map(_.toByte).toArray).order(ByteOrder.LITTLE_ENDIAN)
    Frame(id, Vector.fill(4096)(BigInt(buffer.getInt().toLong & 0xffffffffL)), bytes(golden))
  }
  private def pack(values: Vector[BigInt], width: Int): Vector[Int] = {
    var bits = BigInt(0)
    values.zipWithIndex.foreach { case (value, i) => bits |= value << (i * width) }
    Vector.tabulate((values.size * width + 7) / 8)(i => ((bits >> (8 * i)) & 255).toInt)
  }
  val rdWords: Vector[BigInt] = Vector.tabulate(4096) { i =>
    val left = if (((i / 32) & 1) == 0) 126 else 127
    (BigInt(left) << 23) | BigInt((i * 7919 + 17) & ((1 << 23) - 1))
  }
  val rdBytes: Vector[Int] = Vector(0x41, 0x4c, 0x50, 0x31, 1, 1, 0, 0,
    0, 16, 0, 0, 4, 0, 0, 0, 23, 1, 2, 0, 126, 0, 127, 0) ++ Vector.fill(12)(0) ++
    Vector.tabulate(4) { block =>
      val words = rdWords.slice(block * 1024, (block + 1) * 1024)
      Vector(0, 0) ++ pack(words.map(_ & ((BigInt(1) << 23) - 1)), 23) ++
        pack(words.map(word => (word >> 23) - 126), 1)
    }.flatten
  // Independent decimal-tenths control: the pinned algorithm selects f=7/e=8,
  // a base of -50 and seven-bit deltas for all four vectors.
  val decimalWords: Vector[BigInt] = Vector.tabulate(4096) { i =>
    BigInt(java.lang.Float.floatToRawIntBits(((i % 101 - 50).toDouble / 10.0).toFloat).toLong & 0xffffffffL)
  }
  val decimalBytes: Vector[Int] = Vector(0x41, 0x4c, 0x50, 0x31, 1, 0, 0, 0,
    0, 16, 0, 0, 4, 0, 0, 0) ++ Vector.tabulate(4) { block =>
      Vector(7, 8, 7, 0, 0xce, 0xff, 0xff, 0xff, 0, 0) ++
        pack(Vector.tabulate(1024)(i => BigInt((block * 1024 + i) % 101)), 7)
    }.flatten
  val fixtures: Vector[Frame] = Vector(
    Frame("natural-rd", rdWords, rdBytes),
    Frame("decimal-tenths", decimalWords, decimalBytes),
    scientific("cesm", "data_files/Public_datasets/single_frames/cesm_atm_cldhgh_frame0000.dat",
      "evaluation/results/p6_hardware_parity_alp_20260923/oracle_streams/cesm.alp1"),
    scientific("hurricane", "data_files/Public_datasets/single_frames/hurricane_isabel_cloud_f48_frame0000.dat",
      "evaluation/results/p6_hardware_parity_alp_20260923/oracle_streams/hurricane.alp1"))

  def command(port: FrameCommand, count: Int, id: Int): Unit = {
    port.contractVersion.poke(ProtocolVersion.current.U); port.frameId.poke(id.U)
    port.inputCountKnown.poke(true.B); port.inputItemCount.poke(count.U)
    port.sourceCountKnown.poke(true.B); port.sourceItemCount.poke(4096.U)
    port.elementBits.poke(32.U); port.signedData.poke(false.B); port.flags.poke(0.U)
  }
}

class R85AlpCompleteFrameSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  import R85AlpFrameFixtures._
  behavior of "whole ALP modular/fused boundary alternatives"

  for (variant <- Vector("modular", "streamed", "fused")) {
    val fused = variant == "fused"
    val streamed = variant == "streamed"
    it should s"preserve complete RD and decimal bytes with source gaps and stalls (encoder variant=$variant)" in {
      test(new AlpFp32FrameCompressor4096(usePipelinedArithmetic = true, useFusedRdBoundary = fused, useStreamedRdBoundary = streamed))
        .withAnnotations(Seq(VerilatorBackendAnnotation, VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B); dut.io.result.ready.poke(false.B); dut.clock.step()
        for ((frame, frameIndex) <- fixtures.zipWithIndex; stalls <- Vector(false, true)) {
          var wait = 0
          while (!dut.io.cfg.ready.peekBoolean() && wait < 20) { dut.clock.step(); wait += 1 }
          dut.io.cfg.ready.expect(true.B)
          command(dut.io.cfg.bits, 4096, 120 + frameIndex)
          dut.io.cfg.valid.poke(true.B); dut.clock.step(); dut.io.cfg.valid.poke(false.B)
          var input = 0; var cycles = 1L; var offering = false
          val observed = ArrayBuffer.empty[Int]
          var held: Option[Vector[BigInt]] = None
          while (!dut.io.result.valid.peekBoolean() && cycles < 4000000) {
            if (!offering && input < 4096 && (!stalls || cycles % 11 != 4)) offering = true
            dut.io.in.valid.poke(offering.B)
            if (input < 4096) {
              dut.io.in.bits.samples(0).poke(frame.words(input).U); dut.io.in.bits.nSamples.poke(1.U)
              dut.io.in.bits.frameStart.poke((input == 0).B); dut.io.in.bits.frameEnd.poke((input == 4095).B)
            }
            val ready = !stalls || cycles % 7 != 3
            dut.io.out.ready.poke(ready.B)
            val valid = dut.io.out.valid.peekBoolean()
            val payload = dut.io.out.bits.elements.values.map(_.peek().litValue).toVector
            held.foreach { previous => assert(valid && previous == payload) }
            held = if (valid && !ready) Some(payload) else None
            if (valid && ready) {
              val pos = observed.size
              assert(pos < frame.bytes.size)
              dut.io.out.bits.nBytes.expect(1.U)
              dut.io.out.bits.frameStart.expect((pos == 0).B)
              dut.io.out.bits.frameEnd.expect((pos == frame.bytes.size - 1).B)
              observed += dut.io.out.bits.data.peek().litValue.toInt
            }
            val accepted = offering && dut.io.in.ready.peekBoolean()
            dut.clock.step(); cycles += 1
            if (accepted) { input += 1; offering = false }
          }
          dut.io.in.valid.poke(false.B); dut.io.result.valid.expect(true.B)
          input shouldBe 4096
          dut.io.result.bits.frameId.expect((120 + frameIndex).U)
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.inputItems.expect(4096.U)
          dut.io.result.bits.outputItems(0).expect(frame.bytes.size.U)
          dut.io.result.bits.outputBytes(0).expect(frame.bytes.size.U)
          dut.io.result.bits.blockCount.expect(4.U)
          observed.toVector shouldBe frame.bytes
          println(s"R85_ALP_FRAME|direction=encoder|variant=$variant|workload=${frame.id}|stalls=$stalls|cycles=$cycles|bytes=${observed.size}|status=PASS")
          val result = dut.io.result.bits.peek()
          dut.clock.step(3); dut.io.result.valid.expect(true.B); dut.io.result.bits.expect(result)
          dut.io.result.ready.poke(true.B); dut.clock.step(); dut.io.result.ready.poke(false.B)
        }
      }
    }

    it should s"reconstruct independent RD and decimal frames with stalls (decoder variant=$variant)" in {
      test(new AlpFp32FrameDecompressor4096(useFusedRdBoundary = fused, useStreamedRdBoundary = streamed))
        .withAnnotations(Seq(VerilatorBackendAnnotation, VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B); dut.io.result.ready.poke(false.B); dut.clock.step()
        for ((frame, frameIndex) <- fixtures.zipWithIndex; stalls <- Vector(false, true)) {
          var wait = 0
          while (!dut.io.cfg.ready.peekBoolean() && wait < 20) { dut.clock.step(); wait += 1 }
          dut.io.cfg.ready.expect(true.B)
          command(dut.io.cfg.bits, frame.bytes.size, 140 + frameIndex)
          dut.io.cfg.valid.poke(true.B); dut.clock.step(); dut.io.cfg.valid.poke(false.B)
          var input = 0; var cycles = 1L; var offering = false
          val observed = ArrayBuffer.empty[BigInt]
          var held: Option[Vector[BigInt]] = None
          while (!dut.io.result.valid.peekBoolean() && cycles < 4000000) {
            if (!offering && input < frame.bytes.size && (!stalls || cycles % 11 != 4)) offering = true
            dut.io.in.valid.poke(offering.B)
            if (input < frame.bytes.size) {
              dut.io.in.bits.data.poke(frame.bytes(input).U); dut.io.in.bits.nBytes.poke(1.U)
              dut.io.in.bits.frameStart.poke((input == 0).B)
              dut.io.in.bits.frameEnd.poke((input == frame.bytes.size - 1).B)
            }
            val ready = !stalls || cycles % 7 != 3
            dut.io.out.ready.poke(ready.B)
            val valid = dut.io.out.valid.peekBoolean()
            val payload = Vector(dut.io.out.bits.samples(0).peek().litValue,
              dut.io.out.bits.nSamples.peek().litValue, dut.io.out.bits.frameStart.peek().litValue,
              dut.io.out.bits.frameEnd.peek().litValue)
            held.foreach { previous => assert(valid && previous == payload) }
            held = if (valid && !ready) Some(payload) else None
            if (valid && ready) {
              val pos = observed.size
              assert(pos < 4096)
              dut.io.out.bits.nSamples.expect(1.U)
              dut.io.out.bits.frameStart.expect((pos == 0).B); dut.io.out.bits.frameEnd.expect((pos == 4095).B)
              observed += dut.io.out.bits.samples(0).peek().litValue
            }
            val accepted = offering && dut.io.in.ready.peekBoolean()
            dut.clock.step(); cycles += 1
            if (accepted) { input += 1; offering = false }
          }
          dut.io.in.valid.poke(false.B); dut.io.result.valid.expect(true.B)
          input shouldBe frame.bytes.size
          dut.io.result.bits.frameId.expect((140 + frameIndex).U)
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.inputItems.expect(frame.bytes.size.U)
          dut.io.result.bits.outputItems(0).expect(4096.U)
          dut.io.result.bits.outputBytes(0).expect(16384.U)
          dut.io.result.bits.blockCount.expect(4.U)
          observed.toVector shouldBe frame.words
          println(s"R85_ALP_FRAME|direction=decoder|variant=$variant|workload=${frame.id}|stalls=$stalls|cycles=$cycles|bytes=${frame.bytes.size}|status=PASS")
          val result = dut.io.result.bits.peek()
          dut.clock.step(3); dut.io.result.valid.expect(true.B); dut.io.result.bits.expect(result)
          dut.io.result.ready.poke(true.B); dut.clock.step(); dut.io.result.ready.poke(false.B)
        }
      }
    }
  }
}
