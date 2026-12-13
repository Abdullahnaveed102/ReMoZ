/*
 * ReMoZ | characterization | Step2HighPriorityDatapathServiceSpec
 *
 * - Measure seven exact representative block services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.coding.{BlockDeltaZigZagEncoder, ZeroBitmapSplitter}
import modularhwcomp.quantization.{
  BankedBlockStepDequantizer,
  ParallelIterativeBlockStepQuantizer,
  ZeroAnchorBlockDequantizer,
  ZeroAnchorBlockQuantizer
}
import modularhwcomp.statistics.FloatingSequentialBlockMinMax
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact no-stall service points for the first high-priority datapath batch. */
class Step2HighPriorityDatapathServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 high-priority datapath service characterization"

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

  private def record(
      results: ArrayBuffer[Result],
      caseName: String,
      sourceType: String,
      cycles: Int,
      serviceRateClass: String,
      workload: String,
      workItems: Int = 64
  ): Unit = results += Result(
    caseName, sourceType, workItems, cycles, cycles, 1, 1,
    serviceRateClass, workload)

  it should "measure seven exact representative block services" in {
    val results = ArrayBuffer.empty[Result]

    test(new ZeroAnchorBlockQuantizer(16, 64, 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(11.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.tag.frameId.poke(11.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (lane <- 0 until 64) dut.io.in.bits.samples(lane).poke(lane.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 1000) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      dut.io.out.bits.base.expect(0.U)
      dut.io.out.bits.bitWidth.expect(5.U)
      for (lane <- 0 until 64)
        dut.io.out.bits.offsets(lane).expect(((lane + 1) / 3).U)
      dut.clock.step()
      cycles += 1
      record(results, "zero_anchor_quantizer_u16x64_l8_step2",
        "ZeroAnchorBlockQuantizer", cycles,
        "eight-lane-iterative-division-plus-width-scan",
        "one full UInt16x64 block; E=1; output always ready")
    }

    test(new ZeroAnchorBlockDequantizer(16, 64, 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(12.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.tag.frameId.poke(12.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(0.U)
      dut.io.in.bits.bitWidth.poke(6.U)
      for (lane <- 0 until 64) dut.io.in.bits.offsets(lane).poke(lane.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 1000) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      for (lane <- 0 until 64)
        dut.io.out.bits.samples(lane).expect((lane * 3).U)
      dut.clock.step()
      cycles += 1
      record(results, "zero_anchor_dequantizer_u16x64_l8_step2",
        "ZeroAnchorBlockDequantizer", cycles,
        "eight-lane-banked-multiply-reconstruction",
        "one full UInt16x64 code block; E=1; output always ready")
    }

    test(new ParallelIterativeBlockStepQuantizer(32, 64, 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(13.U)
      dut.io.cfg.bits.quantStep.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.tag.frameId.poke(13.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.min.poke(0.U)
      dut.io.in.bits.max.poke(63.U)
      for (lane <- 0 until 64) dut.io.in.bits.samples(lane).poke(lane.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 1000) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      dut.io.out.bits.base.expect(0.U)
      dut.io.out.bits.bitWidth.expect(5.U)
      for (lane <- 0 until 64)
        dut.io.out.bits.offsets(lane).expect(((lane + 1) / 3).U)
      dut.clock.step()
      cycles += 1
      record(results, "parallel_step_quantizer_u32x64_l8_step2",
        "ParallelIterativeBlockStepQuantizer", cycles,
        "eight-lane-iterative-division-plus-width-scan",
        "one full UInt32x64 block; step=3; output always ready")
    }

    test(new BankedBlockStepDequantizer(32, 64, 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(14.U)
      dut.io.cfg.bits.quantStep.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.tag.frameId.poke(14.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(0.U)
      dut.io.in.bits.bitWidth.poke(6.U)
      for (lane <- 0 until 64) dut.io.in.bits.offsets(lane).poke(lane.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 1000) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      for (lane <- 0 until 64)
        dut.io.out.bits.samples(lane).expect((lane * 3).U)
      dut.clock.step()
      cycles += 1
      record(results, "banked_step_dequantizer_u32x64_l8_step2",
        "BankedBlockStepDequantizer", cycles,
        "eight-lane-banked-multiply-reconstruction",
        "one full UInt32x64 code block; step=3; output always ready")
    }

    test(new FloatingSequentialBlockMinMax(ScalarFormat.binary32, 128)) { dut =>
      val base = BigInt("3f800000", 16)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(15.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(128.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (lane <- 0 until 128) dut.io.in.bits.samples(lane).poke((base + lane).U)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 300) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 300)
      dut.io.out.bits.minBits.expect(base.U)
      dut.io.out.bits.maxBits.expect((base + 127).U)
      dut.clock.step()
      cycles += 1
      record(results, "floating_minmax_binary32x128_step2",
        "FloatingSequentialBlockMinMax", cycles,
        "one-pattern-per-cycle-numeric-scan",
        "one full finite binary32x128 block; output always ready",
        workItems = 128)
    }

    test(new ZeroBitmapSplitter(16, 64)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(16.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (lane <- 0 until 64)
        dut.io.in.bits.samples(lane).poke((if (lane == 63) 1 else 0).U)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.out.bits.raw.expect(false.B)
      dut.io.out.bits.bitmap.expect((BigInt(1) << 63).U)
      dut.io.out.bits.valueCount.expect(1.U)
      dut.io.out.bits.values(0).expect(1.U)
      dut.clock.step()
      cycles += 1
      record(results, "zero_bitmap_splitter_u16x64_step2",
        "ZeroBitmapSplitter", cycles,
        "one-sample-per-cycle-scan-plus-registered-decision",
        "one UInt16x64 block with one nonzero value; output always ready")
    }

    test(new BlockDeltaZigZagEncoder(16, 64, signedData = false)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(17.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (lane <- 0 until 64) dut.io.in.bits.samples(lane).poke(lane.U)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 1
      while (!dut.io.out.valid.peekBoolean() && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.out.bits.base.expect(0.U)
      dut.io.out.bits.bitWidth.expect(2.U)
      dut.io.out.bits.offsets(0).expect(0.U)
      for (lane <- 1 until 64) dut.io.out.bits.offsets(lane).expect(2.U)
      dut.clock.step()
      cycles += 1
      record(results, "block_delta_zigzag_encoder_u16x64_step2",
        "BlockDeltaZigZagEncoder", cycles,
        "one-sample-per-cycle-restartable-delta-scan",
        "one monotonically increasing UInt16x64 block; output always ready")
    }

    assert(results.size == 7)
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
      "evaluation/results/step2_high_priority_datapath_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
