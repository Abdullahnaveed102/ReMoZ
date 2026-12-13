/*
 * ReMoZ | characterization | HighReuseBlockServiceCharacterizationSpec
 *
 * - Measure the four canonical UInt16x64 block services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.blocking.{BlockCollector, BlockExpander, BlockScheduler}
import modularhwcomp.statistics.SequentialBlockMinMax
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Deterministic no-stall service traces for the shared UInt16 block boundary.
  *
  * Cycle one is the edge accepting the first work item after any configuration
  * handshake.  `totalCycles` ends at the edge accepting the final result.  The
  * generated table is intentionally separate from correctness specs: it is a
  * measured representative service point, not a universal peak-rate claim.
  */
class HighReuseBlockServiceCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "high-reuse block service characterization"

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

  it should "measure the four canonical UInt16x64 block services" in {
    val results = ArrayBuffer.empty[Result]

    test(new BlockScheduler(sampleBits = 16, maxBlockSize = 64)) { dut =>
      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.blockSize.poke(64.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var firstOutput = 0
      for (index <- 0 until 64) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.samples(0).poke(index.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 63).B)
        dut.io.in.ready.expect(true.B)
        dut.io.out.valid.expect(true.B)
        if (firstOutput == 0) firstOutput = index + 1
        dut.io.out.bits.sample.expect(index.U)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      results += Result(
        "block_scheduler_u16_b64_step2",
        "BlockScheduler",
        64, 64, firstOutput, 64, 64,
        "fixed-ii-one-stream-service",
        "one 64-sample frame; continuous input; output always ready"
      )
    }

    test(new BlockCollector(sampleBits = 16, maxBlockSize = 64)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var cycles = 0
      for (index <- 0 until 64) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.sample.poke(index.U)
        dut.io.in.bits.frameId.poke(2.U)
        dut.io.in.bits.blockIndex.poke(0.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 63).B)
        dut.io.in.bits.blockStart.poke((index == 0).B)
        dut.io.in.bits.blockEnd.poke((index == 63).B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      var firstOutput = 0
      var accepted = false
      while (!accepted && cycles < 80) {
        if (dut.io.out.valid.peek().litToBoolean) {
          firstOutput = cycles + 1
          dut.io.out.bits.tag.itemCount.expect(64.U)
          dut.io.out.bits.samples(63).expect(63.U)
          accepted = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(accepted)
      results += Result(
        "block_collector_u16_b64_step2",
        "BlockCollector",
        64, cycles, firstOutput, 64, 1,
        "serial-input-complete-block-service",
        "one full UInt16x64 block; continuous input; output always ready"
      )
    }

    test(new BlockExpander(sampleBits = 16, maxBlockSize = 64)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(3.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (index <- 0 until 64) {
        dut.io.in.bits.samples(index).poke(index.U)
      }
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      var cycles = 1
      dut.io.in.valid.poke(false.B)
      var outputs = 0
      var firstOutput = 0
      while (outputs < 64 && cycles < 80) {
        if (dut.io.out.valid.peek().litToBoolean) {
          if (firstOutput == 0) firstOutput = cycles + 1
          dut.io.out.bits.samples(0).expect(outputs.U)
          outputs += 1
        }
        dut.clock.step()
        cycles += 1
      }
      assert(outputs == 64)
      results += Result(
        "block_expander_u16_b64_step2",
        "BlockExpander",
        64, cycles, firstOutput, 1, 64,
        "complete-block-serial-output-service",
        "one full UInt16x64 block; output always ready"
      )
    }

    test(new SequentialBlockMinMax(
      sampleBits = 16, maxBlockSize = 64, signedData = false
    )) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(4.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (index <- 0 until 64) {
        dut.io.in.bits.samples(index).poke((63 - index).U)
      }
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      var cycles = 1
      dut.io.in.valid.poke(false.B)
      var accepted = false
      var firstOutput = 0
      while (!accepted && cycles < 100) {
        if (dut.io.out.valid.peek().litToBoolean) {
          firstOutput = cycles + 1
          dut.io.out.bits.min.expect(0.U)
          dut.io.out.bits.max.expect(63.U)
          accepted = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(accepted)
      results += Result(
        "sequential_min_max_u16_b64_step2",
        "SequentialBlockMinMax",
        64, cycles, firstOutput, 1, 1,
        "complete-block-sequential-scan-service",
        "one full unsigned UInt16x64 block; output always ready"
      )
    }

    assert(results.size == 4)
    val header = Seq(
      "case_name", "source_type", "work_items", "total_cycles",
      "first_output_cycles", "input_span_cycles", "output_span_cycles",
      "service_rate_class", "workload", "work_items_per_cycle"
    ).mkString(",")
    val lines = results.map { result =>
      Seq(
        result.caseName,
        result.sourceType,
        result.workItems,
        result.totalCycles,
        result.firstOutputCycles,
        result.inputSpanCycles,
        result.outputSpanCycles,
        result.serviceRateClass,
        result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f"
      ).mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_high_reuse_block_service_20260929"
    )
    Files.createDirectories(output)
    Files.write(
      output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n").getBytes(StandardCharsets.UTF_8)
    )
  }
}
