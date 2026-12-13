/*
 * ReMoZ | characterization | Step2RemainingPriorityServiceSpec
 *
 * - Measure artifact construction and addressed dense-side storage.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.coding.{
  SparseHuffmanArtifactProducedStore,
  SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram
}
import modularhwcomp.storage.DenseSideFrameStoreAddressed
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Deterministic service traces for the last high-priority public boundaries
  * that already have retained U280 physical evidence but lacked cycle rows.
  *
  * Each DUT is elaborated with the qualified production capacity. The 64-item
  * traces deliberately remain small enough for routine regression while still
  * exercising exact framing, artifact construction, explicit BRAM ownership,
  * addressed replay, and release.
  */
class Step2RemainingPriorityServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 remaining priority service characterization"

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

  it should "measure artifact construction and addressed dense-side storage" in {
    val results = ArrayBuffer.empty[Result]

    test(new SparseHuffmanArtifactProducedStore(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(200000)
      dut.io.cfg.valid.poke(false.B)
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.histogramRead.valid.poke(false.B)
      dut.io.histogramOut.ready.poke(false.B)
      dut.io.codebookRead.valid.poke(false.B)
      dut.io.codebookOut.ready.poke(false.B)
      dut.io.treeRead.valid.poke(false.B)
      dut.io.treeOut.ready.poke(false.B)
      dut.io.release.valid.poke(false.B)

      val entries = Vector((0, 24), (3, 18), (9, 13), (17, 9))
      dut.io.cfg.bits.frameId.poke(71.U)
      dut.io.cfg.bits.symbolCount.poke(64.U)
      dut.io.cfg.bits.entryCount.poke(entries.size.U)
      dut.io.cfg.bits.symbolOffset.poke(0.U)
      dut.io.cfg.bits.stateNum.poke(19.U)
      dut.io.cfg.bits.nodeCount.poke((2 * entries.size - 1).U)
      dut.io.cfg.bits.rootIndex.poke((2 * entries.size - 2).U)
      dut.io.cfg.bits.metadata.poke("h10203040".U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var cycles = 1
      entries.zipWithIndex.foreach { case ((symbol, frequency), index) =>
        dut.io.histogramIn.bits.index.poke(index.U)
        dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
        dut.io.histogramIn.bits.entry.frequency.poke(frequency.U)
        dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
        dut.io.histogramIn.bits.frameEnd.poke((index == entries.size - 1).B)
        dut.io.histogramIn.valid.poke(true.B)
        while (!dut.io.histogramIn.ready.peekBoolean()) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        dut.clock.step()
        cycles += 1
        dut.io.histogramIn.valid.poke(false.B)
      }
      var firstOutput = 0
      while (!dut.io.descriptor.valid.peekBoolean() && cycles < 200000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200000)
      firstOutput = cycles
      dut.io.descriptor.bits.frameId.expect(71.U)
      dut.io.descriptor.bits.symbolCount.expect(64.U)
      dut.io.descriptor.bits.entryCount.expect(entries.size.U)
      dut.clock.step()
      cycles += 1
      for (sourceType <- Seq(
        "SparseHuffmanArtifactProducerStreamed",
        "SparseHuffmanArtifactProducedStore")) {
        results += Result(
          "sparse_huffman_produced_store_4096x128_trace64_step2_" + sourceType,
          sourceType, 64, cycles, firstOutput, entries.size, 1,
          "connected-histogram-to-addressed-artifact-build-service",
          "production-capacity 4096x128 artifact boundary; four-entry histogram summing to 64")
      }
    }

    test(new SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(300000)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.histogramRead.valid.poke(false.B)
      dut.io.histogramOut.ready.poke(false.B)
      dut.io.codebookRead.valid.poke(false.B)
      dut.io.codebookOut.ready.poke(false.B)
      dut.io.treeRead.valid.poke(false.B)
      dut.io.treeOut.ready.poke(false.B)
      dut.io.release.valid.poke(false.B)

      val symbols = Vector.tabulate(64) { index =>
        if (index < 24) 0 else if (index < 42) 3 else if (index < 55) 9 else 17
      }
      dut.io.cfg.bits.frameId.poke(72.U)
      dut.io.cfg.bits.symbolCount.poke(symbols.size.U)
      dut.io.cfg.bits.metadata.poke("h50607080".U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var cycles = 1
      for ((symbol, index) <- symbols.zipWithIndex) {
        dut.io.in.bits.symbol.poke(symbol.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == symbols.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peekBoolean()) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        dut.clock.step()
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      while (!dut.io.descriptor.valid.peekBoolean() && cycles < 300000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 300000)
      dut.io.descriptor.bits.frameId.expect(72.U)
      dut.io.descriptor.bits.symbolCount.expect(64.U)
      dut.io.descriptor.bits.entryCount.expect(4.U)
      val firstOutput = cycles
      dut.clock.step()
      cycles += 1
      results += Result(
        "sparse_huffman_symbol_store_bram_4096x128_trace64_step2",
        "SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram",
        64, cycles, firstOutput, 64, 1,
        "symbol-histogram-artifact-build-store-service",
        "production-capacity 4096x128 boundary; 64 symbols; four unique symbols")
    }

    test(new DenseSideFrameStoreAddressed(
      denseBits = 7,
      sideBits = 16,
      maxDenseItems = 4096,
      maxSideItems = 4096,
      frameIdBits = 16,
      metadataBits = 39,
      sideSentinel = Some(0),
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(2000)
      dut.io.cfg.valid.poke(false.B)
      dut.io.denseIn.valid.poke(false.B)
      dut.io.sideIn.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.denseRead.valid.poke(false.B)
      dut.io.denseOut.ready.poke(true.B)
      dut.io.sideRead.valid.poke(false.B)
      dut.io.sideOut.ready.poke(true.B)
      dut.io.release.valid.poke(false.B)

      dut.io.cfg.bits.frameId.poke(73.U)
      dut.io.cfg.bits.denseCount.poke(64.U)
      dut.io.cfg.bits.metadata.poke("h123456789a".U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var cycles = 1
      var sideValue = 0
      for (index <- 0 until 64) {
        val needsSide = index % 8 == 0
        dut.io.denseIn.bits.data.poke((if (needsSide) 0 else index + 1).U)
        dut.io.denseIn.bits.needsSide.poke(needsSide.B)
        dut.io.denseIn.bits.frameStart.poke((index == 0).B)
        dut.io.denseIn.bits.frameEnd.poke((index == 63).B)
        dut.io.denseIn.valid.poke(true.B)
        dut.io.sideIn.valid.poke(needsSide.B)
        if (needsSide) dut.io.sideIn.bits.data.poke((0x2000 + sideValue).U)
        dut.io.denseIn.ready.expect(true.B)
        if (needsSide) dut.io.sideIn.ready.expect(true.B)
        dut.clock.step()
        cycles += 1
        if (needsSide) sideValue += 1
      }
      dut.io.denseIn.valid.poke(false.B)
      dut.io.sideIn.valid.poke(false.B)
      dut.io.descriptor.valid.expect(true.B)
      dut.io.descriptor.bits.frameId.expect(73.U)
      dut.io.descriptor.bits.denseCount.expect(64.U)
      dut.io.descriptor.bits.sideCount.expect(8.U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      cycles += 1
      dut.io.descriptor.ready.poke(false.B)
      val firstOutput = cycles

      var received = 0
      var requested = 0
      while (received < 64 && cycles < 2000) {
        dut.io.denseRead.valid.poke((requested < 64).B)
        if (requested < 64) dut.io.denseRead.bits.poke(requested.U)
        val requestFire = requested < 64 && dut.io.denseRead.ready.peekBoolean()
        val responseFire = dut.io.denseOut.valid.peekBoolean()
        if (responseFire) {
          val needsSide = received % 8 == 0
          dut.io.denseOut.bits.data.expect((if (needsSide) 0 else received + 1).U)
          dut.io.denseOut.bits.needsSide.expect(needsSide.B)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (requestFire) requested += 1
      }
      assert(requested == 64 && received == 64)
      results += Result(
        "dense_side_frame_store_addressed_7x16_4096_trace64_step2",
        "DenseSideFrameStoreAddressed", 64, cycles, firstOutput, 64, 64,
        "collect-publish-addressed-replay-service",
        "production-capacity explicit-BRAM store; 64 dense values; eight side values; sequential replay")
    }

    assert(results.size == 4)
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
      "evaluation/results/step2_remaining_priority_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
