/*
 * ReMoZ | characterization | Step2NumericAdapterServiceSpec
 *
 * - Measure nine exact numeric and byte-format services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.adapters._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact representative services for public numeric and Int32 byte adapters. */
class Step2NumericAdapterServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 numeric adapter service characterization"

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
  private val Mask64 = (BigInt(1) << 64) - 1
  private def fp32(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def fp64(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & Mask64

  it should "measure nine exact numeric and byte-format services" in {
    val results = ArrayBuffer.empty[Result]

    test(new Binary32ToSignedInt64Rna) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 200) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) dut.io.in.bits.storedBits.poke(fp32(sent.toFloat).U)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.valueBits.expect(received.U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Binary32ToSignedInt64Rna", Items, cycles, first,
        Items, Items, "pipelined-fp32-to-int64-service",
        "64 exact nonnegative integral binary32 values converted with RNA")
    }

    test(new SignedInt64ToBinary32Rne) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 200) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) dut.io.in.bits.valueBits.poke(sent.U)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.storedBits.expect(fp32(received.toFloat).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("SignedInt64ToBinary32Rne", Items, cycles, first,
        Items, Items, "four-stage-int64-to-fp32-service",
        "64 exact nonnegative signed-int64 values converted with RNE")
    }

    test(new UnsignedInt64ToBinary64Rne) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 200) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) dut.io.in.bits.value.poke(sent.U)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.storedBits.expect(fp64(received.toDouble).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("UnsignedInt64ToBinary64Rne", Items, cycles, first,
        Items, Items, "registered-uint64-to-fp64-service",
        "64 exact small unsigned-int64 values converted with RNE")
    }

    test(new Binary64ToSignedInt64Rne) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 5000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) dut.io.in.bits.storedBits.poke(fp64((sent + 1).toDouble).U)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.valueBits.expect((received + 1).U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Binary64ToSignedInt64Rne", Items, cycles, first,
        Items, Items, "iterative-fp64-to-int64-service",
        "64 exact positive integral binary64 values converted with RNE")
    }

    test(new Binary64FiniteToBinary32Rne) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 400) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) dut.io.in.bits.storedBits.poke(fp64((sent + 1).toDouble).U)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.storedBits.expect(fp32((received + 1).toFloat).U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Binary64FiniteToBinary32Rne", Items, cycles, first,
        Items, Items, "checked-fp64-to-fp32-service",
        "64 exact positive integral binary64 values narrowed to binary32")
    }

    test(new PositiveUInt32ToBinary64) { dut =>
      var cycles = 0; var first = 0
      for (index <- 0 until Items) {
        val value = index + 1
        dut.io.in.poke(value.U)
        dut.io.valid.expect(true.B)
        dut.io.out.expect(fp64(value.toDouble).U)
        if (first == 0) first = cycles + 1
        dut.clock.step(); cycles += 1
      }
      results += Result("PositiveUInt32ToBinary64", Items, cycles, first,
        Items, Items, "combinational-positive-uint32-to-fp64-service",
        "64 positive UInt32 values converted exactly to binary64")
    }

    test(new PositiveBinary64ToUInt32) { dut =>
      var cycles = 0; var first = 0
      for (index <- 0 until Items) {
        val value = index + 1
        dut.io.in.poke(fp64(value.toDouble).U)
        dut.io.valid.expect(true.B)
        dut.io.out.expect(value.U)
        if (first == 0) first = cycles + 1
        dut.clock.step(); cycles += 1
      }
      results += Result("PositiveBinary64ToUInt32", Items, cycles, first,
        Items, Items, "combinational-positive-fp64-to-uint32-service",
        "64 positive integral binary64 values converted exactly to UInt32")
    }

    val words = Vector.tabulate(Items)(index => BigInt(0x10203040L + index))
    test(new FixedInt32LittleEndianSerializer(64)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(101.U)
      dut.io.cfg.bits.itemCount.poke(Items.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent = 0; var bytes = 0; var cycles = 1; var first = 0
      while (bytes < Items * 4 && cycles < 1000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) dut.io.in.bits.poke(words(sent).U)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          val expected = ((words(bytes / 4) >> (8 * (bytes % 4))) & 0xff).toInt
          dut.io.out.bits.data.expect(expected.U)
          bytes += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && bytes == Items * 4)
      results += Result("FixedInt32LittleEndianSerializer", Items, cycles,
        first, Items, Items * 4, "int32-to-scalar-byte-service",
        "64 exact Int32 bit patterns serialized to 256 little-endian bytes")
    }

    test(new FixedInt32LittleEndianParser(64)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(102.U)
      dut.io.cfg.bits.itemCount.poke(Items.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent = 0; var received = 0; var cycles = 1; var first = 0
      while (received < Items && cycles < 1000) {
        dut.io.in.valid.poke((sent < Items * 4).B)
        if (sent < Items * 4) {
          val byte = ((words(sent / 4) >> (8 * (sent % 4))) & 0xff).toInt
          dut.io.in.bits.data.poke(byte.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items * 4 - 1).B)
        }
        val inFire = sent < Items * 4 && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.expect(words(received).U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items * 4 && received == Items)
      results += Result("FixedInt32LittleEndianParser", Items, cycles, first,
        Items * 4, Items, "scalar-byte-to-int32-service",
        "256 little-endian bytes parsed to 64 exact Int32 bit patterns")
    }

    assert(results.size == 9)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("numeric_adapter_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_numeric_adapter_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
