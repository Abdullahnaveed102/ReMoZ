/*
 * ReMoZ | characterization | Step2BitstreamCodecServiceSpec
 *
 * - Measure encoder, decoder, and fixed-width inverse services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.coding.{
  HuffmanPrefixDecoder,
  HuffmanPrefixEncoder,
  SerialFixedWidthBlockUnpacker
}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact representative service measurements for public bitstream codecs. */
class Step2BitstreamCodecServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 bitstream codec service characterization"

  private final case class Result(
      caseName: String,
      sourceType: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String
  )

  private val symbols = Vector(3, 5, 9, 12)
  private val entries = Vector(
    (3, 0x0, 1), (5, 0x2, 2), (9, 0x6, 3), (12, 0x7, 3))
  private val encodedBits = Vector(0, 1, 0, 1, 1, 0, 1, 1, 1)

  it should "measure encoder, decoder, and fixed-width inverse services" in {
    val results = ArrayBuffer.empty[Result]

    test(new HuffmanPrefixEncoder(16, 64, 16, 16)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.codebook.bits.frameId.poke(31.U)
      dut.io.codebook.bits.symbolCount.poke(4.U)
      dut.io.codebook.bits.entryCount.poke(4.U)
      for (index <- 0 until 16) {
        val entry = entries.lift(index).getOrElse((0, 0, 0))
        dut.io.codebook.bits.entries(index).symbol.poke(entry._1.U)
        dut.io.codebook.bits.entries(index).code.poke(entry._2.U)
        dut.io.codebook.bits.entries(index).bitLength.poke(entry._3.U)
      }
      dut.io.codebook.valid.poke(true.B)
      dut.io.codebook.ready.expect(true.B)
      dut.clock.step()
      dut.io.codebook.valid.poke(false.B)
      var sent = 0
      var observed = Vector.empty[Int]
      var cycles = 0
      var firstOutput = 0
      while (observed.size < encodedBits.size && cycles < 100) {
        dut.io.in.valid.poke((sent < symbols.size).B)
        if (sent < symbols.size) {
          dut.io.in.bits.symbol.poke(symbols(sent).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == symbols.size - 1).B)
        }
        val inFire = sent < symbols.size && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (firstOutput == 0) firstOutput = cycles + 1
          observed :+= (if (dut.io.out.bits.bit.peekBoolean()) 1 else 0)
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == symbols.size && observed == encodedBits)
      results += Result("huffman_prefix_encoder_16x64x16_step2",
        "HuffmanPrefixEncoder", symbols.size, cycles, firstOutput,
        cycles - encodedBits.size + symbols.size, encodedBits.size,
        "one-bit-per-cycle-explicit-codebook-service",
        "four UInt16 symbols encoded to nine exact MSB-first bits")
    }

    test(new HuffmanPrefixDecoder(16, 64, 16, 16)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.codebook.bits.frameId.poke(32.U)
      dut.io.codebook.bits.symbolCount.poke(4.U)
      dut.io.codebook.bits.entryCount.poke(4.U)
      for (index <- 0 until 16) {
        val entry = entries.lift(index).getOrElse((0, 0, 0))
        dut.io.codebook.bits.entries(index).symbol.poke(entry._1.U)
        dut.io.codebook.bits.entries(index).code.poke(entry._2.U)
        dut.io.codebook.bits.entries(index).bitLength.poke(entry._3.U)
      }
      dut.io.codebook.valid.poke(true.B)
      dut.io.codebook.ready.expect(true.B)
      dut.clock.step()
      dut.io.codebook.valid.poke(false.B)
      var sent = 0
      var observed = Vector.empty[Int]
      var cycles = 0
      var firstOutput = 0
      while (observed.size < symbols.size && cycles < 100) {
        dut.io.in.valid.poke((sent < encodedBits.size).B)
        if (sent < encodedBits.size) {
          dut.io.in.bits.bit.poke((encodedBits(sent) != 0).B)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == encodedBits.size - 1).B)
        }
        val inFire = sent < encodedBits.size && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (firstOutput == 0) firstOutput = cycles + 1
          observed :+= dut.io.out.bits.symbol.peek().litValue.toInt
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == encodedBits.size && observed == symbols)
      results += Result("huffman_prefix_decoder_16x64x16_step2",
        "HuffmanPrefixDecoder", symbols.size, cycles, firstOutput,
        encodedBits.size, symbols.size,
        "one-bit-per-cycle-prefix-decode-service",
        "nine exact MSB-first bits decoded to four UInt16 symbols")
    }

    test(new SerialFixedWidthBlockUnpacker(16, 64)) { dut =>
      val codes = (0 until 64).map(_ & 3)
      val payload = codes.zipWithIndex.foldLeft(BigInt(0)) {
        case (word, (code, index)) => word | (BigInt(code) << (2 * index))
      }
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(33.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(10.U)
      dut.io.in.bits.bitWidth.poke(2.U)
      dut.io.in.bits.nBits.poke(128.U)
      dut.io.in.bits.nBytes.poke(16.U)
      dut.io.in.bits.payload.poke(payload.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 200) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200)
      codes.zipWithIndex.foreach { case (code, index) =>
        dut.io.out.bits.offsets(index).expect(code.U)
      }
      dut.clock.step()
      cycles += 1
      results += Result("serial_fixed_width_unpacker_u16x64_w2_step2",
        "SerialFixedWidthBlockUnpacker", 64, cycles, cycles, 1, 1,
        "one-payload-bit-per-cycle-block-service",
        "one UInt16x64 block with 2-bit LSB-first codes")
    }

    assert(results.size == 3)
    val header = Seq(
      "case_name", "source_type", "work_items", "total_cycles",
      "first_output_cycles", "input_span_cycles", "output_span_cycles",
      "service_rate_class", "workload", "work_items_per_cycle"
    ).mkString(",")
    val lines = results.map { result =>
      Seq(
        result.caseName, result.sourceType, result.workItems,
        result.totalCycles, result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f"
      ).mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_bitstream_codec_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
