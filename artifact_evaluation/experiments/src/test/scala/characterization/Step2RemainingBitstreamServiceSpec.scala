/*
 * ReMoZ | characterization | Step2RemainingBitstreamServiceSpec
 *
 * - Measure six exact reciprocal bitstream services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.coding._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Exact no-stall service measurements for the remaining public reciprocal
  * bitstream primitives.  The workloads exercise complete bounded services
  * rather than isolated combinational probes and independently check every
  * reconstructed value or emitted byte/word.
  */
class Step2RemainingBitstreamServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 remaining bitstream service characterization"

  private final case class Result(
      sourceType: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String)

  it should "measure six exact reciprocal bitstream services" in {
    val results = ArrayBuffer.empty[Result]

    test(new BlockOffsetEncoder(sampleBits = 16, maxBlockSize = 64)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(1.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.min.poke("h8000".U)
      dut.io.in.bits.max.poke("h803f".U)
      dut.io.in.bits.range.poke(63.U)
      dut.io.in.bits.bitWidth.poke(6.U)
      dut.io.in.bits.constant.poke(false.B)
      for (index <- 0 until 64)
        dut.io.in.bits.samples(index).poke((0x8000 + index).U)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(true.B)
      for (index <- 0 until 64)
        dut.io.out.bits.offsets(index).expect(index.U)
      dut.clock.step()
      results += Result("BlockOffsetEncoder", 64, 1, 1, 1, 1,
        "one-block-combinational-service",
        "one exact 64-sample signed16-pattern block")
    }

    test(new BlockOffsetDecoder(sampleBits = 16, maxBlockSize = 64)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(1.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke("h8000".U)
      dut.io.in.bits.bitWidth.poke(6.U)
      for (index <- 0 until 64)
        dut.io.in.bits.offsets(index).poke(index.U)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(true.B)
      for (index <- 0 until 64)
        dut.io.out.bits.samples(index).expect((0x8000 + index).U)
      dut.clock.step()
      results += Result("BlockOffsetDecoder", 64, 1, 1, 1, 1,
        "one-block-combinational-service",
        "one exact 64-sample signed16-pattern block")
    }

    test(new FramedMsbEntropyBitToByte(maxBits = 512)) { dut =>
      val bits = Vector.tabulate(64)(index => ((index * 5 + 3) & 1) != 0)
      val expected = bits.grouped(8).map { group =>
        group.zipWithIndex.foldLeft(0) { case (byte, (bit, index)) =>
          byte | (if (bit) 1 << (7 - index) else 0)
        }
      }.toVector
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(9.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var sent = 0; var received = 0; var cycles = 1; var first = 0
      var infoSeen = false
      while ((received < expected.size || !infoSeen) && cycles < 256) {
        dut.io.in.valid.poke((sent < bits.size).B)
        if (sent < bits.size) {
          dut.io.in.bits.bit.poke(bits(sent).B)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == bits.size - 1).B)
        }
        val inFire = sent < bits.size && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.data.expect(expected(received).U)
          received += 1
        }
        if (dut.io.info.valid.peekBoolean()) {
          dut.io.info.bits.bitCount.expect(64.U)
          dut.io.info.bits.byteCount.expect(8.U)
          infoSeen = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == 64 && received == 8 && infoSeen)
      results += Result("FramedMsbEntropyBitToByte", 64, cycles, first,
        1 + 64, 8, "framed-bit-to-byte-service",
        "one exact 64-bit entropy frame producing eight bytes")
    }

    val fieldValues = Vector.tabulate(64)(index => (index * 257 + 11) & 0xffff)
    test(new LsbBitReservoirWriter(maxFieldBits = 136, wordBits = 64)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < 16 && cycles < 512) {
        dut.io.in.valid.poke((sent < fieldValues.size).B)
        if (sent < fieldValues.size) {
          dut.io.in.bits.data.poke(fieldValues(sent).U)
          dut.io.in.bits.bitCount.poke(16.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == fieldValues.size - 1).B)
        }
        val inFire = sent < fieldValues.size && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          val expectedWord = (0 until 4).foldLeft(BigInt(0)) { (word, lane) =>
            word | (BigInt(fieldValues(received * 4 + lane)) << (lane * 16))
          }
          dut.io.out.bits.data.expect(expectedWord.U)
          dut.io.out.bits.validBits.expect(64.U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == 64 && received == 16)
      results += Result("LsbBitReservoirWriter", 64, cycles, first,
        64, 16, "bounded-field-to-word-service",
        "one frame of 64 exact 16-bit fields producing 16 words")
    }

    val packedWords = fieldValues.grouped(4).map { group =>
      group.zipWithIndex.foldLeft(BigInt(0)) { case (word, (value, lane)) =>
        word | (BigInt(value) << (lane * 16))
      }
    }.toVector
    test(new LsbBitReservoirReader(maxReadBits = 64, wordBits = 64)) { dut =>
      dut.io.out.ready.poke(true.B)
      var wordSent = 0; var requestSent = 0; var received = 0
      var cycles = 0; var first = 0
      while (received < 65 && cycles < 512) {
        dut.io.in.valid.poke((wordSent < packedWords.size).B)
        if (wordSent < packedWords.size) {
          dut.io.in.bits.data.poke(packedWords(wordSent).U)
          dut.io.in.bits.validBits.poke(64.U)
          dut.io.in.bits.frameStart.poke((wordSent == 0).B)
          dut.io.in.bits.frameEnd.poke((wordSent == packedWords.size - 1).B)
        }
        dut.io.request.valid.poke((requestSent < 65).B)
        if (requestSent < 65) {
          val finish = requestSent == 64
          dut.io.request.bits.bitCount.poke((if (finish) 0 else 16).U)
          dut.io.request.bits.finishFrame.poke(finish.B)
        }
        val wordFire = wordSent < packedWords.size && dut.io.in.ready.peekBoolean()
        val requestFire = requestSent < 65 && dut.io.request.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          if (received < 64) {
            dut.io.out.bits.data.expect(fieldValues(received).U)
            dut.io.out.bits.bitCount.expect(16.U)
            dut.io.out.bits.frameEnd.expect(false.B)
          } else {
            dut.io.out.bits.bitCount.expect(0.U)
            dut.io.out.bits.frameEnd.expect(true.B)
          }
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (wordFire) wordSent += 1
        if (requestFire) requestSent += 1
      }
      assert(wordSent == 16 && requestSent == 65 && received == 65)
      results += Result("LsbBitReservoirReader", 64, cycles, first,
        16 + 65, 65, "request-driven-word-to-field-service",
        "one 16-word frame reconstructed as 64 exact 16-bit fields")
    }

    test(new SerialFixedWidthBlockPacker(
      sampleBits = 16, maxBlockSize = 64)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(3.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(100.U)
      dut.io.in.bits.bitWidth.poke(8.U)
      for (index <- 0 until 64)
        dut.io.in.bits.offsets(index).poke(((index * 3) & 0xff).U)
      dut.io.in.valid.poke(true.B)
      var cycles = 0; var first = 0; var accepted = false; var received = false
      while (!received && cycles < 1024) {
        val inFire = dut.io.in.valid.peekBoolean() && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          first = cycles + 1
          dut.io.out.bits.nBits.expect(512.U)
          dut.io.out.bits.nBytes.expect(64.U)
          received = true
        }
        dut.clock.step(); cycles += 1
        if (inFire) { accepted = true; dut.io.in.valid.poke(false.B) }
      }
      assert(accepted && received)
      results += Result("SerialFixedWidthBlockPacker", 64, cycles, first,
        1, 1, "one-bit-per-cycle-serialized-block-service",
        "one 64-code block at eight bits per code")
    }

    assert(results.size == 6)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("remaining_bitstream_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_remaining_bitstream_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
