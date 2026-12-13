/*
 * ReMoZ | characterization | Step2SparseHistogramTreeServiceSpec
 *
 * - Measure six exact sparse histogram and tree services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.coding._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact service traces for sparse histogram validation/counting and tree build. */
class Step2SparseHistogramTreeServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 sparse histogram and tree service characterization"

  private final case class Result(sourceType: String, workItems: Int,
      totalCycles: Int, firstOutputCycles: Int, inputSpanCycles: Int,
      outputSpanCycles: Int, serviceRateClass: String, workload: String)
  private val Values = Vector(5, 1, 5, 3, 1, 2, 7, 3)
  private val Entries = Vector((1, 2), (2, 1), (3, 2), (5, 2), (7, 1))

  it should "measure six exact sparse histogram and tree services" in {
    val results = ArrayBuffer.empty[Result]

    test(new BoundedSparseHistogramRecordValidator(8, 16, 8)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.frameId.poke(1.U)
      dut.io.in.bits.symbolCount.poke(8.U)
      dut.io.in.bits.entryCount.poke(5.U)
      for (index <- 0 until 8) {
        val (symbol, frequency) = if (index < Entries.size) Entries(index) else (0, 0)
        dut.io.in.bits.entries(index).symbol.poke(symbol.U)
        dut.io.in.bits.entries(index).frequency.poke(frequency.U)
      }
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step(); dut.io.in.valid.poke(false.B)
      var cycles = 1; var first = 0
      while (!dut.io.out.valid.peekBoolean() && cycles < 64) {
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
      }
      dut.io.out.valid.expect(true.B); first = cycles + 1
      dut.io.out.bits.entryCount.expect(5.U)
      dut.clock.step(); cycles += 1
      results += Result("BoundedSparseHistogramRecordValidator", 8, cycles,
        first, 1, 1, "whole-record-iterative-validation-service",
        "one canonical eight-lane sparse histogram record")
    }

    test(new BoundedSparseSymbolHistogramIterative(8, 16, 8)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(2.U)
      dut.io.cfg.bits.symbolCount.poke(8.U)
      dut.io.cfg.valid.poke(true.B); dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.cfg.valid.poke(false.B)
      var sent = 0; var first = 0
      while (!dut.io.out.valid.peekBoolean() && cycles < 2048) {
        dut.io.in.valid.poke((sent < Values.size).B)
        if (sent < Values.size) {
          dut.io.in.bits.symbol.poke(Values(sent).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Values.size - 1).B)
        }
        val fire = sent < Values.size && dut.io.in.ready.peekBoolean()
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (fire) sent += 1
      }
      dut.io.in.valid.poke(false.B); assert(sent == 8)
      dut.io.out.valid.expect(true.B); first = cycles + 1
      dut.io.out.bits.entryCount.expect(5.U)
      dut.clock.step(); cycles += 1
      results += Result("BoundedSparseSymbolHistogramIterative", 8, cycles,
        first, cycles - 1, 1, "iterative-linear-lookup-histogram-service",
        "one eight-symbol frame with five distinct symbols")
    }

    test(new BoundedSparseSymbolHistogramPipelined(8, 16, 8)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(3.U)
      dut.io.cfg.bits.symbolCount.poke(8.U)
      dut.io.cfg.valid.poke(true.B); dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.cfg.valid.poke(false.B)
      var sent = 0; var first = 0
      while (!dut.io.out.valid.peekBoolean() && cycles < 256) {
        dut.io.in.valid.poke((sent < Values.size).B)
        if (sent < Values.size) {
          dut.io.in.bits.symbol.poke(Values(sent).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Values.size - 1).B)
        }
        val fire = sent < Values.size && dut.io.in.ready.peekBoolean()
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (fire) sent += 1
      }
      dut.io.in.valid.poke(false.B); assert(sent == 8)
      dut.io.out.valid.expect(true.B); first = cycles + 1
      dut.io.out.bits.entryCount.expect(5.U)
      dut.clock.step(); cycles += 1
      results += Result("BoundedSparseSymbolHistogramPipelined", 8, cycles,
        first, cycles - 1, 1, "two-cycle-reserved-histogram-service",
        "one eight-symbol frame with five distinct symbols")
    }

    test(new BoundedSparseSymbolHistogramStreamedBlockRam(8, 16, 8))
      .withAnnotations(Seq(VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--build-jobs", "1")))) { dut =>
      dut.io.summary.ready.poke(true.B); dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(4.U)
      dut.io.cfg.bits.symbolCount.poke(8.U)
      dut.io.cfg.valid.poke(true.B); dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.cfg.valid.poke(false.B)
      var sent = 0; var output = 0; var first = 0
      while (output < Entries.size && cycles < 4096) {
        dut.io.in.valid.poke((sent < Values.size).B)
        if (sent < Values.size) {
          dut.io.in.bits.symbol.poke(Values(sent).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Values.size - 1).B)
        }
        val fire = sent < Values.size && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.entry.symbol.expect(Entries(output)._1.U)
          dut.io.out.bits.entry.frequency.expect(Entries(output)._2.U)
          output += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (fire) sent += 1
      }
      dut.io.in.valid.poke(false.B)
      assert(sent == 8 && output == Entries.size)
      results += Result("BoundedSparseSymbolHistogramStreamedBlockRam", 8,
        cycles, first, cycles - Entries.size, Entries.size,
        "blockram-histogram-plus-sorted-stream-service",
        "one eight-symbol frame with five streamed entries")
    }

    val treeEntries = Vector.tabulate(8)(index => (index * 31, 1))
    test(new BoundedSparseHuffmanTreeBuilderIterative(8, 64, 8)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.frameId.poke(5.U)
      dut.io.in.bits.symbolCount.poke(8.U)
      dut.io.in.bits.entryCount.poke(8.U)
      for (index <- 0 until 8) {
        dut.io.in.bits.entries(index).symbol.poke(treeEntries(index)._1.U)
        dut.io.in.bits.entries(index).frequency.poke(1.U)
      }
      dut.io.in.valid.poke(true.B); dut.io.in.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peekBoolean() && cycles < 2048) {
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
      }
      val first = cycles + 1
      dut.io.out.bits.nodeCount.expect(15.U)
      dut.clock.step(); cycles += 1
      results += Result("BoundedSparseHuffmanTreeBuilderIterative", 8,
        cycles, first, 1, 1, "scalar-two-minimum-tree-build-service",
        "one exact eight-entry equal-frequency histogram")
    }

    test(new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      8, 64, 8, 8)) { dut =>
      dut.io.tree.ready.poke(true.B); dut.io.codebook.ready.poke(true.B)
      dut.io.in.bits.frameId.poke(6.U)
      dut.io.in.bits.symbolCount.poke(8.U)
      dut.io.in.bits.entryCount.poke(8.U)
      for (index <- 0 until 8) {
        dut.io.in.bits.entries(index).symbol.poke(treeEntries(index)._1.U)
        dut.io.in.bits.entries(index).frequency.poke(1.U)
      }
      dut.io.in.valid.poke(true.B); dut.io.in.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.in.valid.poke(false.B)
      var treeSeen = false; var codebookSeen = false; var first = 0
      while (!codebookSeen && cycles < 4096) {
        if (dut.io.tree.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.tree.bits.nodeCount.expect(15.U); treeSeen = true
        }
        if (dut.io.codebook.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.codebook.bits.entryCount.expect(8.U); codebookSeen = true
        }
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
      }
      assert(treeSeen && codebookSeen)
      results += Result(
        "BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated", 8,
        cycles, first, 1, 2, "tree-build-plus-validated-codebook-service",
        "one exact eight-entry tree and reciprocal codebook artifact")
    }

    assert(results.size == 6)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("sparse_histogram_tree_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_sparse_histogram_tree_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
