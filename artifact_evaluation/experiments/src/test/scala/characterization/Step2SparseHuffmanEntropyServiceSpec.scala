/*
 * ReMoZ | characterization | Step2SparseHuffmanEntropyServiceSpec
 *
 * - Measure exact wide-record and addressed production profiles.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.coding.{SparseHuffmanEntropyBitCount, SparseHuffmanEntropyBitCountAddressed}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Production-parameter no-stall service traces for the two public sparse-
  * Huffman entropy boundaries.
  *
  * The wide-record form accepts the complete histogram and codebook together;
  * the addressed form receives one-cycle-latency narrow reads. Both process
  * the same 128-entry, 4,096-symbol logical artifact and must return the same
  * exact weighted bit count. The table is therefore suitable for an explicit
  * boundary tradeoff, but its cycle counts must not be confused with equal
  * input-transfer costs: the record representations are intentionally
  * different.
  */
class Step2SparseHuffmanEntropyServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 sparse-Huffman entropy service characterization"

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

  private val EntryCount = 128
  private val SymbolCount = 4096
  private val ExpectedBits = SymbolCount * 7

  it should "measure exact wide-record and addressed production profiles" in {
    val results = ArrayBuffer.empty[Result]

    test(new SparseHuffmanEntropyBitCount(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxEntries = EntryCount,
      maxCodeBits = 32
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(2000)
      dut.io.histogram.valid.poke(false.B)
      dut.io.codebook.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.histogram.bits.frameId.poke(91.U)
      dut.io.histogram.bits.symbolCount.poke(SymbolCount.U)
      dut.io.histogram.bits.entryCount.poke(EntryCount.U)
      dut.io.codebook.bits.frameId.poke(91.U)
      dut.io.codebook.bits.symbolCount.poke(SymbolCount.U)
      dut.io.codebook.bits.entryCount.poke(EntryCount.U)
      for (index <- 0 until EntryCount) {
        val symbol = index * 509
        dut.io.histogram.bits.entries(index).symbol.poke(symbol.U)
        dut.io.histogram.bits.entries(index).frequency.poke(32.U)
        dut.io.codebook.bits.entries(index).symbol.poke(symbol.U)
        dut.io.codebook.bits.entries(index).code.poke(index.U)
        dut.io.codebook.bits.entries(index).bitLength.poke(7.U)
      }

      dut.io.histogram.valid.poke(true.B)
      dut.io.codebook.valid.poke(true.B)
      dut.io.histogram.ready.expect(true.B)
      dut.io.codebook.ready.expect(true.B)
      dut.clock.step()
      dut.io.histogram.valid.poke(false.B)
      dut.io.codebook.valid.poke(false.B)
      var cycles = 1
      var accepted = false
      var firstOutput = 0
      while (!accepted && cycles < 1500) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peekBoolean()) {
          firstOutput = cycles + 1
          dut.io.out.bits.frameId.expect(91.U)
          dut.io.out.bits.symbolCount.expect(SymbolCount.U)
          dut.io.out.bits.entryCount.expect(EntryCount.U)
          dut.io.out.bits.bitCount.expect(ExpectedBits.U)
          accepted = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(accepted, "wide-record entropy service timed out")
      results += Result(
        "sparse_huffman_entropy_wide_4096x128_step2",
        "SparseHuffmanEntropyBitCount",
        EntryCount, cycles, firstOutput, 1, 1,
        "whole-record-three-stage-entry-scan",
        "one 4096-symbol/128-entry artifact; paired records accepted together; output always ready"
      )
    }

    test(new SparseHuffmanEntropyBitCountAddressed(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxEntries = EntryCount,
      maxCodeBits = 32,
      metadataBits = 32
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(2500)
      dut.io.descriptor.valid.poke(false.B)
      dut.io.histogramRead.ready.poke(true.B)
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.descriptor.bits.frameId.poke(92.U)
      dut.io.descriptor.bits.symbolCount.poke(SymbolCount.U)
      dut.io.descriptor.bits.entryCount.poke(EntryCount.U)
      dut.io.descriptor.bits.symbolOffset.poke(0.U)
      dut.io.descriptor.bits.stateNum.poke(129.U)
      dut.io.descriptor.bits.nodeCount.poke(255.U)
      dut.io.descriptor.bits.rootIndex.poke(254.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      var cycles = 1
      var histogramPending: Option[Int] = None
      var codebookPending: Option[Int] = None
      var accepted = false
      var firstOutput = 0
      while (!accepted && cycles < 2200) {
        dut.io.histogramIn.valid.poke(histogramPending.nonEmpty.B)
        histogramPending.foreach { index =>
          dut.io.histogramIn.bits.index.poke(index.U)
          dut.io.histogramIn.bits.entry.symbol.poke((index * 509).U)
          dut.io.histogramIn.bits.entry.frequency.poke(32.U)
          dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
          dut.io.histogramIn.bits.frameEnd.poke((index == EntryCount - 1).B)
        }
        dut.io.codebookIn.valid.poke(codebookPending.nonEmpty.B)
        codebookPending.foreach { index =>
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke((index * 509).U)
          dut.io.codebookIn.bits.entry.code.poke(index.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(7.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke((index == EntryCount - 1).B)
        }

        val histogramResponse = histogramPending.nonEmpty &&
          dut.io.histogramIn.ready.peekBoolean()
        val codebookResponse = codebookPending.nonEmpty &&
          dut.io.codebookIn.ready.peekBoolean()
        val histogramRequest =
          if (dut.io.histogramRead.valid.peekBoolean())
            Some(dut.io.histogramRead.bits.peek().litValue.toInt)
          else None
        val codebookRequest =
          if (dut.io.codebookRead.valid.peekBoolean())
            Some(dut.io.codebookRead.bits.peek().litValue.toInt)
          else None

        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peekBoolean()) {
          firstOutput = cycles + 1
          dut.io.out.bits.frameId.expect(92.U)
          dut.io.out.bits.symbolCount.expect(SymbolCount.U)
          dut.io.out.bits.entryCount.expect(EntryCount.U)
          dut.io.out.bits.bitCount.expect(ExpectedBits.U)
          accepted = true
        }
        dut.clock.step()
        cycles += 1

        if (histogramResponse) histogramPending = None
        if (codebookResponse) codebookPending = None
        histogramRequest.foreach(index => histogramPending = Some(index))
        codebookRequest.foreach(index => codebookPending = Some(index))
      }
      assert(accepted, "addressed entropy service timed out")
      results += Result(
        "sparse_huffman_entropy_addressed_4096x128_step2",
        "SparseHuffmanEntropyBitCountAddressed",
        EntryCount, cycles, firstOutput, cycles - 1, 1,
        "one-cycle-addressed-read-entry-scan",
        "one 4096-symbol/128-entry artifact; one-cycle narrow reads; output always ready"
      )
    }

    assert(results.size == 2)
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
      "evaluation/results/step2_sparse_huffman_entropy_service_20260929"
    )
    Files.createDirectories(output)
    Files.write(
      output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8)
    )
  }
}
