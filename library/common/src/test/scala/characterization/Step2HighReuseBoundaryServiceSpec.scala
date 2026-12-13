/*
 * ReMoZ | characterization | Step2HighReuseBoundaryServiceSpec
 *
 * - Measure six representative public services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.adapters.{ScalarFormatLittleEndianParser, ScalarFormatLittleEndianSerializer}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.infrastructure.{ExplicitBlockRam1R1WModule, FramedSampleGuard, SynchronousScalarFifo}
import modularhwcomp.statistics.BitWidthDetector
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Deterministic no-stall service points for small, highly reused boundaries. */
class Step2HighReuseBoundaryServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 high-reuse boundary service characterization"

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

  it should "measure six representative public services" in {
    val results = ArrayBuffer.empty[Result]

    test(new BitWidthDetector(sampleBits = 16, maxBlockSize = 64)) { dut =>
      dut.io.out.ready.poke(true.B)
      for (block <- 0 until 64) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.tag.frameId.poke(1.U)
        dut.io.in.bits.tag.blockIndex.poke(block.U)
        dut.io.in.bits.tag.itemCount.poke(64.U)
        dut.io.in.bits.tag.lastBlock.poke((block == 63).B)
        for (lane <- 0 until 64) dut.io.in.bits.samples(lane).poke((lane + block).U)
        dut.io.in.bits.min.poke(block.U)
        dut.io.in.bits.max.poke((block + 63).U)
        dut.io.in.ready.expect(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.range.expect(63.U)
        dut.io.out.bits.bitWidth.expect(6.U)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      results += Result(
        "bit_width_detector_uint16x64_step2", "BitWidthDetector",
        64, 64, 1, 64, 64, "combinational-decoupled-ii-one",
        "64 full UInt16x64 blocks; continuous input; output always ready")
    }

    test(new FramedSampleGuard(ScalarFormat.UInt(16), lanes = 1)) { dut =>
      dut.io.clear.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.expectedSamples.poke(64.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      for (index <- 0 until 64) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.samples(0).poke(index.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 63).B)
        dut.io.in.ready.expect(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.samples(0).expect(index.U)
        dut.io.done.valid.expect((index == 63).B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      results += Result(
        "framed_sample_guard_uint16_l1_step2", "FramedSampleGuard",
        64, 64, 1, 64, 64, "armed-transparent-ii-one",
        "one configured 64-sample UInt16 frame; output always ready")
    }

    test(new ScalarFormatLittleEndianSerializer(ScalarFormat.binary32)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var samples = 0
      var bytes = 0
      var cycles = 0
      var firstOutput = 0
      while (bytes < 64 && cycles < 200) {
        dut.io.in.valid.poke((samples < 16).B)
        if (samples < 16) {
          dut.io.in.bits.samples(0).poke((BigInt("3f800000", 16) + samples).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((samples == 0).B)
          dut.io.in.bits.frameEnd.poke((samples == 15).B)
        }
        val inputFire = samples < 16 && dut.io.in.ready.peekBoolean()
        val outputFire = dut.io.out.valid.peekBoolean()
        if (outputFire && firstOutput == 0) firstOutput = cycles + 1
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (inputFire) samples += 1
        if (outputFire) bytes += 1
      }
      assert(samples == 16 && bytes == 64)
      results += Result(
        "scalar_le_serializer_binary32_step2", "ScalarFormatLittleEndianSerializer",
        16, cycles, firstOutput, cycles - 1, 64,
        "one-sample-to-four-byte-serial-service",
        "16 binary32 stored-bit samples; continuous source; output always ready")
    }

    test(new ScalarFormatLittleEndianParser(ScalarFormat.binary32)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var bytes = 0
      var samples = 0
      var cycles = 0
      var firstOutput = 0
      while (samples < 16 && cycles < 200) {
        dut.io.in.valid.poke((bytes < 64).B)
        if (bytes < 64) {
          dut.io.in.bits.data.poke((bytes & 0xff).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((bytes == 0).B)
          dut.io.in.bits.frameEnd.poke((bytes == 63).B)
        }
        val inputFire = bytes < 64 && dut.io.in.ready.peekBoolean()
        val outputFire = dut.io.out.valid.peekBoolean()
        if (outputFire && firstOutput == 0) firstOutput = cycles + 1
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (inputFire) bytes += 1
        if (outputFire) samples += 1
      }
      assert(bytes == 64 && samples == 16)
      results += Result(
        "scalar_le_parser_binary32_step2", "ScalarFormatLittleEndianParser",
        16, cycles, firstOutput, 64, 16,
        "four-byte-to-one-sample-serial-service",
        "64 little-endian bytes forming 16 binary32 stored-bit samples; output always ready")
    }

    test(new SynchronousScalarFifo(
      entries = 4096, dataBits = 32, responseDepth = 3,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.enq.valid.poke(false.B)
      dut.io.deq.ready.poke(false.B)
      for (index <- 0 until 64) {
        dut.io.enq.valid.poke(true.B)
        dut.io.enq.bits.poke((BigInt("a5000000", 16) + index).U)
        dut.io.enq.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.enq.valid.poke(false.B)
      dut.io.deq.ready.poke(true.B)
      var outputs = 0
      var cycles = 64
      var firstOutput = 0
      while (outputs < 64 && cycles < 160) {
        if (dut.io.deq.valid.peekBoolean()) {
          if (firstOutput == 0) firstOutput = cycles + 1
          dut.io.deq.bits.expect((BigInt("a5000000", 16) + outputs).U)
          outputs += 1
        }
        dut.clock.step()
        cycles += 1
      }
      assert(outputs == 64)
      results += Result(
        "synchronous_scalar_fifo_4096x32_step2", "SynchronousScalarFifo",
        64, cycles, firstOutput, 64, 64,
        "collect-then-replay-explicit-memory-service",
        "enqueue 64 UInt32 values then drain continuously; explicit BRAM; response depth 3")
    }

    test(new ExplicitBlockRam1R1WModule(depth = 4096, dataBits = 32))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.readEnable.poke(false.B)
        dut.io.writeEnable.poke(true.B)
        for (index <- 0 until 64) {
          dut.io.writeAddress.poke(index.U)
          dut.io.writeData.poke((BigInt("5a000000", 16) + index).U)
          dut.clock.step()
        }
        dut.io.writeEnable.poke(false.B)
        dut.io.readEnable.poke(true.B)
        for (index <- 0 until 64) {
          dut.io.readAddress.poke(index.U)
          dut.clock.step()
          dut.io.readData.expect((BigInt("5a000000", 16) + index).U)
        }
        dut.io.readEnable.poke(false.B)
      }
      results += Result(
        "explicit_bram_1r1w_4096x32_step2", "ExplicitBlockRam1R1WModule",
        64, 64, 1, 64, 64, "registered-read-ii-one",
        "64 preinitialized UInt32 addresses read consecutively")

    assert(results.size == 6)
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
      "evaluation/results/step2_high_reuse_boundary_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
