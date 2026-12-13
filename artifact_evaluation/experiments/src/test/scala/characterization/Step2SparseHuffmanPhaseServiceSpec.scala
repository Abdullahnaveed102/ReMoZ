/*
 * ReMoZ | characterization | Step2SparseHuffmanPhaseServiceSpec
 *
 * - Reuse one production-capacity artifact across all three phases.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.coding.SparseHuffmanArtifactPhaseScheduler
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

/** Exact entropy, tree-replay, and prefix service trace for the shared scheduler. */
class Step2SparseHuffmanPhaseServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 sparse-Huffman phase scheduler service"

  private final case class TreeNode(
      terminal: Boolean,
      symbol: Int = 0,
      left: Int = 0,
      right: Int = 0)

  it should "reuse one production-capacity artifact across all three phases" in {
    test(new SparseHuffmanArtifactPhaseScheduler(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      validateTreeTraversal = false,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(4000)
      dut.io.descriptor.valid.poke(false.B)
      dut.io.histogramRead.ready.poke(true.B)
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.treeRead.ready.poke(true.B)
      dut.io.treeIn.valid.poke(false.B)
      dut.io.entropy.ready.poke(true.B)
      dut.io.reuse.valid.poke(false.B)
      dut.io.tree.ready.poke(true.B)
      dut.io.symbols.valid.poke(false.B)
      dut.io.bits.ready.poke(true.B)

      val histogram = Vector((1, 2), (2, 1), (3, 1))
      val codebook = Vector((1, 0, 1), (2, 2, 2), (3, 3, 2))
      val nodes = Vector(
        TreeNode(terminal = true, symbol = 1),
        TreeNode(terminal = true, symbol = 2),
        TreeNode(terminal = true, symbol = 3),
        TreeNode(terminal = false, left = 0, right = 1),
        TreeNode(terminal = false, left = 3, right = 2))
      val symbols = Vector(1, 2, 3, 1)
      val expectedPreorder = Vector(4, 3, 0, 1, 2)
      val expectedBits = Vector(0, 1, 0, 1, 1, 0)

      dut.io.descriptor.bits.frameId.poke(81.U)
      dut.io.descriptor.bits.symbolCount.poke(symbols.size.U)
      dut.io.descriptor.bits.entryCount.poke(histogram.size.U)
      dut.io.descriptor.bits.symbolOffset.poke(1.U)
      dut.io.descriptor.bits.stateNum.poke(4.U)
      dut.io.descriptor.bits.nodeCount.poke(nodes.size.U)
      dut.io.descriptor.bits.rootIndex.poke(4.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      var cycles = 1
      var firstOutput = 0

      var histogramPending: Option[Int] = None
      var codebookPending: Option[Int] = None
      var entropySeen = false
      while (!entropySeen && cycles < 1000) {
        dut.io.histogramIn.valid.poke(histogramPending.nonEmpty.B)
        histogramPending.foreach { index =>
          val (symbol, frequency) = histogram(index)
          dut.io.histogramIn.bits.index.poke(index.U)
          dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
          dut.io.histogramIn.bits.entry.frequency.poke(frequency.U)
          dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
          dut.io.histogramIn.bits.frameEnd.poke((index == histogram.size - 1).B)
        }
        dut.io.codebookIn.valid.poke(codebookPending.nonEmpty.B)
        codebookPending.foreach { index =>
          val (symbol, code, length) = codebook(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke((index == codebook.size - 1).B)
        }
        val histogramRequest = dut.io.histogramRead.valid.peekBoolean()
        val histogramAddress = dut.io.histogramRead.bits.peek().litValue.toInt
        val histogramResponse = histogramPending.nonEmpty && dut.io.histogramIn.ready.peekBoolean()
        val codebookRequest = dut.io.codebookRead.valid.peekBoolean()
        val codebookAddress = dut.io.codebookRead.bits.peek().litValue.toInt
        val codebookResponse = codebookPending.nonEmpty && dut.io.codebookIn.ready.peekBoolean()
        val entropyFire = dut.io.entropy.valid.peekBoolean()
        if (entropyFire) {
          dut.io.entropy.bits.bitCount.expect(6.U)
          if (firstOutput == 0) firstOutput = cycles + 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (histogramResponse) histogramPending = None
        if (codebookResponse) codebookPending = None
        if (histogramRequest) histogramPending = Some(histogramAddress)
        if (codebookRequest) codebookPending = Some(codebookAddress)
        entropySeen ||= entropyFire
      }
      assert(entropySeen)
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookIn.valid.poke(false.B)

      dut.io.reuse.bits.frameId.poke(81.U)
      dut.io.reuse.bits.encode.poke(true.B)
      dut.io.reuse.valid.poke(true.B)
      while (!dut.io.reuse.ready.peekBoolean()) {
        dut.clock.step()
        cycles += 1
      }
      dut.clock.step()
      cycles += 1
      dut.io.reuse.valid.poke(false.B)

      var treePending: Option[Int] = None
      var preorder = Vector.empty[Int]
      while (preorder.size < nodes.size && cycles < 2000) {
        dut.io.treeIn.valid.poke(treePending.nonEmpty.B)
        treePending.foreach { index =>
          val node = nodes(index)
          dut.io.treeIn.bits.index.poke(index.U)
          dut.io.treeIn.bits.node.terminal.poke(node.terminal.B)
          dut.io.treeIn.bits.node.symbol.poke(node.symbol.U)
          dut.io.treeIn.bits.node.leftValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.leftIndex.poke(node.left.U)
          dut.io.treeIn.bits.node.rightValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.rightIndex.poke(node.right.U)
          dut.io.treeIn.bits.frameStart.poke((index == 0).B)
          dut.io.treeIn.bits.frameEnd.poke((index == nodes.size - 1).B)
        }
        val request = dut.io.treeRead.valid.peekBoolean()
        val address = dut.io.treeRead.bits.peek().litValue.toInt
        val response = treePending.nonEmpty && dut.io.treeIn.ready.peekBoolean()
        val outputFire = dut.io.tree.valid.peekBoolean()
        val source = if (outputFire)
          Some(dut.io.tree.bits.sourceIndex.peek().litValue.toInt) else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (response) treePending = None
        if (request) treePending = Some(address)
        source.foreach(value => preorder :+= value)
      }
      assert(preorder == expectedPreorder)
      dut.io.treeIn.valid.poke(false.B)

      codebookPending = None
      var symbolIndex = 0
      var bits = Vector.empty[Int]
      var prefixStart = 0
      var prefixFirstOutput = 0
      var completeSeen = false
      while ((!completeSeen || bits.size < expectedBits.size) && cycles < 3000) {
        dut.io.codebookIn.valid.poke(codebookPending.nonEmpty.B)
        codebookPending.foreach { index =>
          val (symbol, code, length) = codebook(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke((index == codebook.size - 1).B)
        }
        dut.io.symbols.valid.poke((symbolIndex < symbols.size).B)
        if (symbolIndex < symbols.size) {
          dut.io.symbols.bits.symbol.poke(symbols(symbolIndex).U)
          dut.io.symbols.bits.frameStart.poke((symbolIndex == 0).B)
          dut.io.symbols.bits.frameEnd.poke((symbolIndex == symbols.size - 1).B)
        }
        val request = dut.io.codebookRead.valid.peekBoolean()
        val address = dut.io.codebookRead.bits.peek().litValue.toInt
        if (request && prefixStart == 0) prefixStart = cycles + 1
        val response = codebookPending.nonEmpty && dut.io.codebookIn.ready.peekBoolean()
        val symbolFire = symbolIndex < symbols.size && dut.io.symbols.ready.peekBoolean()
        val bitFire = dut.io.bits.valid.peekBoolean()
        val bit = if (bitFire) {
          if (prefixFirstOutput == 0) prefixFirstOutput = cycles + 1
          Some(if (dut.io.bits.bits.bit.peekBoolean()) 1 else 0)
        } else None
        val complete = dut.io.complete.valid.peekBoolean()
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (response) codebookPending = None
        if (request) codebookPending = Some(address)
        if (symbolFire) symbolIndex += 1
        bit.foreach(value => bits :+= value)
        completeSeen ||= complete
      }
      assert(symbolIndex == symbols.size)
      assert(bits == expectedBits)
      assert(completeSeen)
      assert(prefixStart > 0 && prefixFirstOutput >= prefixStart)

      val prefixCycles = cycles - prefixStart + 1
      val root = Paths.get(System.getProperty("user.dir")).getParent
      val output = root.resolve(
        "evaluation/results/step2_sparse_huffman_phase_service_20260929")
      Files.createDirectories(output)
      val header = Seq(
        "case_name", "source_type", "work_items", "total_cycles",
        "first_output_cycles", "input_span_cycles", "output_span_cycles",
        "service_rate_class", "workload", "work_items_per_cycle"
      ).mkString(",")
      val schedulerRow = Seq(
        "sparse_huffman_phase_scheduler_4096x128_trace4_step2",
        "SparseHuffmanArtifactPhaseScheduler", symbols.size, cycles,
        firstOutput, histogram.size + codebook.size + nodes.size,
        expectedBits.size, "entropy-tree-prefix-shared-artifact-service",
        "production-capacity scheduler; exact three-entry artifact and four-symbol encode",
        f"${symbols.size.toDouble / cycles}%.12f").mkString(",")
      val prefixRow = Seq(
        "sparse_huffman_prefix_read_client_4096x128_trace4_step2",
        "SparseHuffmanPrefixEncoderReadClient", symbols.size, prefixCycles,
        prefixFirstOutput - prefixStart + 1, codebook.size, expectedBits.size,
        "addressed-codebook-load-plus-prefix-encode-service",
        "production-capacity prefix client within scheduler; four symbols to six exact bits",
        f"${symbols.size.toDouble / prefixCycles}%.12f").mkString(",")
      Files.write(output.resolve("cycle_results.csv"),
        s"$header\n$schedulerRow\n$prefixRow\n".getBytes(StandardCharsets.UTF_8))
    }
  }
}
