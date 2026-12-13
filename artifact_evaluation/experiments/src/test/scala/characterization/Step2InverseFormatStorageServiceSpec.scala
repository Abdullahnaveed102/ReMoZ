/*
 * ReMoZ | characterization | Step2InverseFormatStorageServiceSpec
 *
 * - Measure eight exact representative services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.adapters.{
  ScalarSampleLittleEndianParser,
  ScalarSampleLittleEndianSerializer
}
import modularhwcomp.coding.{
  BlockDeltaZigZagDecoder,
  ZeroBitmapCompactor,
  ZeroBitmapJoiner
}
import modularhwcomp.infrastructure.SynchronousByteStore
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.quantization.{
  Binary32Binary64AbsoluteErrorChecker,
  Binary32ExactAbsoluteErrorChecker
}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact services for inverse, byte-format, validation, and byte-store paths. */
class Step2InverseFormatStorageServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 inverse/format/storage service characterization"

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

  private def bits32(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)
  private def bits64(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) &
      ((BigInt(1) << 64) - 1)

  it should "measure eight exact representative services" in {
    val results = ArrayBuffer.empty[Result]

    test(new BlockDeltaZigZagDecoder(16, 64, signedData = false)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(21.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(0.U)
      dut.io.in.bits.bitWidth.poke(2.U)
      dut.io.in.bits.offsets(0).poke(0.U)
      for (lane <- 1 until 64) dut.io.in.bits.offsets(lane).poke(2.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 100) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      for (lane <- 0 until 64) dut.io.out.bits.samples(lane).expect(lane.U)
      dut.clock.step()
      cycles += 1
      results += Result("block_delta_zigzag_decoder_u16x64_step2",
        "BlockDeltaZigZagDecoder", 64, cycles, cycles, 1, 1,
        "one-code-per-cycle-recurrence",
        "one restartable 64-code unsigned block; output always ready")
    }

    test(new ZeroBitmapCompactor(16, 64)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(22.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (lane <- 0 until 64)
        dut.io.in.bits.samples(lane).poke((if (lane == 63) 19 else 0).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.out.bits.bitmap.expect((BigInt(1) << 63).U)
      dut.io.out.bits.valueCount.expect(1.U)
      dut.io.out.bits.values(0).expect(19.U)
      for (lane <- 1 until 64) dut.io.out.bits.values(lane).expect(0.U)
      dut.clock.step()
      cycles += 1
      results += Result("zero_bitmap_compactor_u16x64_step2",
        "ZeroBitmapCompactor", 64, cycles, cycles, 1, 1,
        "one-sample-per-cycle-stable-compaction",
        "one UInt16x64 block with one final-position nonzero")
    }

    test(new ZeroBitmapJoiner(16, 64)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(23.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.raw.poke(false.B)
      dut.io.in.bits.bitmap.poke((BigInt(1) << 63).U)
      dut.io.in.bits.valueCount.poke(1.U)
      dut.io.in.bits.values(0).poke(19.U)
      for (lane <- 1 until 64) dut.io.in.bits.values(lane).poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      for (lane <- 0 until 63) dut.io.out.bits.samples(lane).expect(0.U)
      dut.io.out.bits.samples(63).expect(19.U)
      dut.clock.step()
      cycles += 1
      results += Result("zero_bitmap_joiner_u16x64_step2",
        "ZeroBitmapJoiner", 64, cycles, cycles, 1, 1,
        "one-position-per-cycle-sparse-expansion",
        "one UInt16x64 sparse record with one final-position nonzero")
    }

    test(new ScalarSampleLittleEndianSerializer(16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      var acceptedSamples = 0
      var acceptedBytes = 0
      var firstOutput = 0
      var cycles = 0
      while (acceptedBytes < 32 && cycles < 100) {
        dut.io.in.valid.poke((acceptedSamples < 16).B)
        if (acceptedSamples < 16) {
          dut.io.in.bits.samples(0).poke((0x1200 + acceptedSamples).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((acceptedSamples == 0).B)
          dut.io.in.bits.frameEnd.poke((acceptedSamples == 15).B)
        }
        val inFire = acceptedSamples < 16 && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire && firstOutput == 0) firstOutput = cycles + 1
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (inFire) acceptedSamples += 1
        if (outFire) acceptedBytes += 1
      }
      assert(acceptedSamples == 16 && acceptedBytes == 32)
      results += Result("scalar_sample_le_serializer_u16_step2",
        "ScalarSampleLittleEndianSerializer", 16, cycles, firstOutput,
        cycles - 1, 32, "one-sample-to-two-byte-serial-service",
        "16 UInt16 samples in one frame; output always ready")
    }

    test(new ScalarSampleLittleEndianParser(16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      var acceptedBytes = 0
      var acceptedSamples = 0
      var firstOutput = 0
      var cycles = 0
      while (acceptedSamples < 16 && cycles < 100) {
        dut.io.in.valid.poke((acceptedBytes < 32).B)
        if (acceptedBytes < 32) {
          dut.io.in.bits.data.poke((acceptedBytes & 0xff).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((acceptedBytes == 0).B)
          dut.io.in.bits.frameEnd.poke((acceptedBytes == 31).B)
        }
        val inFire = acceptedBytes < 32 && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire && firstOutput == 0) firstOutput = cycles + 1
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (inFire) acceptedBytes += 1
        if (outFire) acceptedSamples += 1
      }
      assert(acceptedBytes == 32 && acceptedSamples == 16)
      results += Result("scalar_sample_le_parser_u16_step2",
        "ScalarSampleLittleEndianParser", 16, cycles, firstOutput,
        32, 16, "two-byte-to-one-sample-serial-service",
        "32 bytes forming 16 UInt16 samples; output always ready")
    }

    test(new SynchronousByteStore(8192, 2, 3)) { dut =>
      dut.io.read.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      for (address <- 0 until 64) {
        dut.io.write.valid.poke(true.B)
        dut.io.write.bits.address.poke(address.U)
        dut.io.write.bits.data.poke((address ^ 0x5a).U)
        dut.io.write.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.write.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var requests = 0
      var responses = 0
      var cycles = 0
      var firstOutput = 0
      while (responses < 64 && cycles < 100) {
        dut.io.read.valid.poke((requests < 64).B)
        if (requests < 64) {
          dut.io.read.bits.address.poke(requests.U)
          dut.io.read.bits.tag.poke((requests & 3).U)
        }
        val readFire = requests < 64 && dut.io.read.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (firstOutput == 0) firstOutput = cycles + 1
          dut.io.out.bits.data.expect((responses ^ 0x5a).U)
          dut.io.out.bits.tag.expect((responses & 3).U)
        }
        dut.clock.step()
        cycles += 1
        if (readFire) requests += 1
        if (outFire) responses += 1
      }
      assert(requests == 64 && responses == 64)
      results += Result("synchronous_byte_store_8192_step2",
        "SynchronousByteStore", 64, cycles, firstOutput, 64, 64,
        "one-cycle-read-pipelined-response-service",
        "64 preinitialized consecutive addressed byte reads")
    }

    test(new Binary32Binary64AbsoluteErrorChecker) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.originalBits.poke(bits32(1.0f).U)
      dut.io.in.bits.reconstructedBits.poke(bits32(1.25f).U)
      dut.io.in.bits.errorBoundBits.poke(bits64(0.5).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.out.bits.withinBound.expect(true.B)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.exceptionFlags.expect(0.U)
      dut.io.out.bits.status.expect(StreamStatus.Success)
      dut.clock.step()
      cycles += 1
      results += Result("binary32_binary64_error_checker_step2",
        "Binary32Binary64AbsoluteErrorChecker", 1, cycles, cycles, 1, 1,
        "single-request-mixed-precision-error-check",
        "|1.25 - 1.0| <= binary64(0.5)")
    }

    test(new Binary32ExactAbsoluteErrorChecker) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.originalBits.poke(bits32(1.0f).U)
      dut.io.in.bits.reconstructedBits.poke(bits32(1.25f).U)
      dut.io.in.bits.errorBoundBits.poke(bits32(0.5f).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.out.bits.proofValid.expect(true.B)
      dut.io.out.bits.pass.expect(true.B)
      dut.io.out.bits.status.expect(StreamStatus.Success)
      dut.clock.step()
      cycles += 1
      results += Result("binary32_exact_error_checker_step2",
        "Binary32ExactAbsoluteErrorChecker", 1, cycles, cycles, 1, 1,
        "single-request-five-limb-exact-error-check",
        "exact |1.25 - 1.0| <= binary32(0.5)")
    }

    assert(results.size == 8)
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
      "evaluation/results/step2_inverse_format_storage_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
