/*
 * ReMoZ | characterization | Step2ReciprocalFormatServiceSpec
 *
 * - Measure twelve exact reciprocal module services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.adapters._
import modularhwcomp.coding._
import modularhwcomp.protocol._
import modularhwcomp.quantization._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Exact, always-ready service traces for public reciprocal format modules.
  *
  * Functional suites already cover stalls, malformed inputs, recovery, and
  * maximum extents.  This suite adds one deterministic representative trace
  * per public source type so the Step-2 audit can compare service schedules
  * without conflating an encoder with its reciprocal decoder.
  */
class Step2ReciprocalFormatServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 reciprocal format service characterization"

  private final case class Result(
      sourceType: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String)

  private val Items = 64
  private val Mask32 = (BigInt(1) << 32) - 1

  private def pokeCode(
      bits: CodeBeat,
      value: BigInt,
      start: Boolean,
      end: Boolean): Unit = {
    bits.codes(0).poke(value.U)
    bits.nCodes.poke(1.U)
    bits.frameStart.poke(start.B)
    bits.frameEnd.poke(end.B)
  }

  it should "measure twelve exact reciprocal module services" in {
    val results = ArrayBuffer.empty[Result]
    val cutParameters = AlpRdStoredWordCutParameters.binary32
    val cutWords = Vector.tabulate(Items) { index =>
      BigInt((0x10203040L + index * 0x01010101L) & 0xffffffffL)
    }

    test(new BoundedStoredWordCutSplitter(cutParameters)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          val width = 16 + sent % 16
          dut.io.in.bits.storedBits.poke(cutWords(sent).U)
          dut.io.in.bits.rightWidth.poke(width.U)
          dut.io.in.bits.isValid.poke(true.B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          val width = 16 + received % 16
          val mask = (BigInt(1) << width) - 1
          dut.io.out.bits.leftBits.expect((cutWords(received) >> width).U)
          dut.io.out.bits.rightBits.expect((cutWords(received) & mask).U)
          dut.io.out.bits.rightWidth.expect(width.U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("BoundedStoredWordCutSplitter", Items, cycles, first,
        Items, Items, "one-entry-elastic-cut-split-service",
        "64 binary32 stored words split across runtime right widths 16 through 31")
    }

    test(new BoundedStoredWordCutJoiner(cutParameters)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          val width = 16 + sent % 16
          val mask = (BigInt(1) << width) - 1
          dut.io.in.bits.leftBits.poke((cutWords(sent) >> width).U)
          dut.io.in.bits.rightBits.poke((cutWords(sent) & mask).U)
          dut.io.in.bits.rightWidth.poke(width.U)
          dut.io.in.bits.isValid.poke(true.B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.storedBits.expect(cutWords(received).U)
          dut.io.out.bits.rightWidth.expect((16 + received % 16).U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("BoundedStoredWordCutJoiner", Items, cycles, first,
        Items, Items, "one-entry-elastic-cut-join-service",
        "64 canonical binary32 left/right records joined without bit loss")
    }

    // A fixed reference followed by zero errors is a legal, independently
    // obvious CCSDS trace: every reconstructed sample remains 12345.
    test(new CcsdsPredictionErrorMapper(16, signedData = false)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) pokeCode(dut.io.in.bits,
          if (sent == 0) BigInt(12345) else BigInt(0),
          sent == 0, sent == Items - 1)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.codes(0).expect(
            (if (received == 0) 12345 else 0).U)
          dut.io.out.bits.nCodes.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == Items - 1).B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("CcsdsPredictionErrorMapper", Items, cycles, first,
        Items, Items, "one-entry-elastic-ccsds-map-service",
        "one UInt16 reference followed by 63 legal zero prediction errors")
    }

    test(new CcsdsPredictionErrorUnmapper(16, signedData = false)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) pokeCode(dut.io.in.bits,
          if (sent == 0) BigInt(12345) else BigInt(0),
          sent == 0, sent == Items - 1)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.codes(0).expect(
            (if (received == 0) 12345 else 0).U)
          dut.io.out.bits.nCodes.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == Items - 1).B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("CcsdsPredictionErrorUnmapper", Items, cycles, first,
        Items, Items, "one-entry-elastic-ccsds-unmap-service",
        "one UInt16 reference followed by 63 mapped zero prediction errors")
    }

    val lsbWords = Vector.tabulate(Items) { index =>
      (BigInt("0706050403020100", 16) + BigInt(index) * BigInt("0808080808080808", 16)) &
        ((BigInt(1) << 64) - 1)
    }
    test(new LsbWordToByteStream) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var bytes = 0; var cycles = 0; var first = 0
      while (bytes < Items * 8 && cycles < 2000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.data.poke(lsbWords(sent).U)
          dut.io.in.bits.validBits.poke(64.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          val expected = (lsbWords(bytes / 8) >> (8 * (bytes % 8))) & 0xff
          dut.io.out.bits.data.expect(expected.U)
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect((bytes == 0).B)
          dut.io.out.bits.frameEnd.expect((bytes == Items * 8 - 1).B)
          bytes += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && bytes == Items * 8)
      results += Result("LsbWordToByteStream", Items, cycles, first,
        Items, Items * 8, "serialized-64b-word-to-byte-service",
        "64 complete LSB-first 64-bit words materialized as 512 little-endian bytes")
    }

    test(new ByteStreamToLsbWord) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 2000) {
        dut.io.in.valid.poke((sent < Items * 8).B)
        if (sent < Items * 8) {
          val value = (lsbWords(sent / 8) >> (8 * (sent % 8))) & 0xff
          dut.io.in.bits.data.poke(value.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items * 8 - 1).B)
        }
        val inFire = sent < Items * 8 && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.data.expect(lsbWords(received).U)
          dut.io.out.bits.validBits.expect(64.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == Items - 1).B)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items * 8 && received == Items)
      results += Result("ByteStreamToLsbWord", Items, cycles, first,
        Items * 8, Items, "serialized-byte-to-64b-word-service",
        "512 little-endian scalar bytes reassembled into 64 exact LSB-first words")
    }

    val msbFields = Vector.tabulate(Items)(index => (index * 5 + 1) & 1)
    val msbBytes = msbFields.grouped(8).map { group =>
      group.zipWithIndex.foldLeft(0) { case (value, (field, slot)) =>
        value | (field << (7 - slot))
      }
    }.toVector
    test(new MsbFixedFieldPacker(1, Items)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.fieldCount.poke(Items.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent = 0; var bytes = 0; var cycles = 1; var first = 0
      while (bytes < msbBytes.size && cycles < 512) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.value.poke(msbFields(sent).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.data.expect(msbBytes(bytes).U)
          bytes += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && bytes == msbBytes.size)
      results += Result("MsbFixedFieldPacker", Items, cycles, first,
        Items, msbBytes.size, "configured-msb-field-pack-service",
        "64 one-bit fields packed MSB-first into 8 canonical scalar bytes")
    }

    test(new MsbFixedFieldParser(1, Items)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.fieldCount.poke(Items.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent = 0; var received = 0; var cycles = 1; var first = 0
      while (received < Items && cycles < 512) {
        dut.io.in.valid.poke((sent < msbBytes.size).B)
        if (sent < msbBytes.size) {
          dut.io.in.bits.data.poke(msbBytes(sent).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == msbBytes.size - 1).B)
        }
        val inFire = sent < msbBytes.size && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.value.expect(msbFields(received).U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == Items - 1).B)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == msbBytes.size && received == Items)
      results += Result("MsbFixedFieldParser", Items, cycles, first,
        msbBytes.size, Items, "configured-msb-field-parse-service",
        "8 canonical MSB-first bytes parsed into 64 exact one-bit fields")
    }

    val flags = Vector.tabulate(Items)(index => ((index * 17 + 3) % 7) < 3)
    val bitmapBytes = flags.grouped(8).map { group =>
      group.zipWithIndex.foldLeft(0) { case (value, (flag, bit)) =>
        if (flag) value | (1 << bit) else value
      }
    }.toVector
    test(new PositionFlagBitmapPacker(Items)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.positionCount.poke(Items.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent = 0; var bytes = 0; var cycles = 1; var first = 0
      while (bytes < bitmapBytes.size && cycles < 512) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.flag.poke(flags(sent).B)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.data.expect(bitmapBytes(bytes).U)
          bytes += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && bytes == bitmapBytes.size)
      results += Result("PositionFlagBitmapPacker", Items, cycles, first,
        Items, bitmapBytes.size, "configured-lsb-bitmap-pack-service",
        "64 ordered flags packed LSB-position-first into 8 canonical bytes")
    }

    test(new PositionFlagBitmapParser(Items)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.positionCount.poke(Items.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent = 0; var received = 0; var cycles = 1; var first = 0
      while (received < Items && cycles < 512) {
        dut.io.in.valid.poke((sent < bitmapBytes.size).B)
        if (sent < bitmapBytes.size) {
          dut.io.in.bits.data.poke(bitmapBytes(sent).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == bitmapBytes.size - 1).B)
        }
        val inFire = sent < bitmapBytes.size && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.flag.expect(flags(received).B)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == Items - 1).B)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == bitmapBytes.size && received == Items)
      results += Result("PositionFlagBitmapParser", Items, cycles, first,
        bitmapBytes.size, Items, "configured-lsb-bitmap-parse-service",
        "8 canonical bitmap bytes parsed into 64 exact ordered flags")
    }

    val dictionaryParameters = AlpRdSmallDictionaryParameters.binary32
    val dictionary = Vector(11, 19, 23, 31, 43, 47, 59, 61)
    val keys = Vector.tabulate(Items) { index =>
      if (index % 5 == 4) 1000 + index else dictionary(index % dictionary.size)
    }
    test(new SmallDictionaryEncoder(dictionaryParameters)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.key.poke(keys(sent).U)
          dut.io.in.bits.entryCount.poke(dictionary.size.U)
          dut.io.in.bits.isValid.poke(true.B)
          for (slot <- dictionary.indices)
            dut.io.in.bits.dictionary(slot).poke(dictionary(slot).U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          val hit = dictionary.indexOf(keys(received))
          dut.io.out.bits.dictionaryIndex.expect((if (hit >= 0) hit else 0).U)
          dut.io.out.bits.isException.expect((hit < 0).B)
          dut.io.out.bits.exceptionKey.expect((if (hit < 0) keys(received) else 0).U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("SmallDictionaryEncoder", Items, cycles, first,
        Items, Items, "one-entry-elastic-small-dictionary-encode-service",
        "64 exact 16-bit keys encoded against an eight-entry dictionary with 12 misses")
    }

    test(new SmallDictionaryDecoder(dictionaryParameters)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          val hit = dictionary.indexOf(keys(sent))
          dut.io.in.bits.dictionaryIndex.poke((if (hit >= 0) hit else 0).U)
          dut.io.in.bits.isException.poke((hit < 0).B)
          dut.io.in.bits.exceptionKey.poke((if (hit < 0) keys(sent) else 0).U)
          dut.io.in.bits.entryCount.poke(dictionary.size.U)
          dut.io.in.bits.isValid.poke(true.B)
          for (slot <- dictionary.indices)
            dut.io.in.bits.dictionary(slot).poke(dictionary(slot).U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.key.expect(keys(received).U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("SmallDictionaryDecoder", Items, cycles, first,
        Items, Items, "one-entry-elastic-small-dictionary-decode-service",
        "64 dictionary hit/exception records decoded to exact 16-bit keys")
    }

    assert(results.size == 12)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("reciprocal_format_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_reciprocal_format_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
