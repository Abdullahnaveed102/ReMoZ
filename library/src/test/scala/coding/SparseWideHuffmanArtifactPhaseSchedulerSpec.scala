/*
 * ReMoZ | coding | SparseWideHuffmanArtifactPhaseSchedulerSpec
 *
 * - Share one artifact set across all phases for UInt16 symbols.
 * - Complete analysis-only reuse without touching tree or symbols.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Phase ownership and wide-symbol coverage for the shared scheduler. */
class SparseWideHuffmanArtifactPhaseSchedulerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private final case class TreeNode(
      terminal: Boolean,
      symbol: Int = 0,
      left: Int = 0,
      right: Int = 0)

  private def initialize(
      dut: SparseWideHuffmanArtifactPhaseScheduler): Unit = {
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
  }

  private def sendDescriptor(
      dut: SparseWideHuffmanArtifactPhaseScheduler,
      frameId: Int,
      symbolCount: Int,
      entryCount: Int): Unit = {
    dut.io.descriptor.bits.frameId.poke(frameId.U)
    dut.io.descriptor.bits.symbolCount.poke(symbolCount.U)
    dut.io.descriptor.bits.entryCount.poke(entryCount.U)
    dut.io.descriptor.bits.symbolOffset.poke(0.U)
    dut.io.descriptor.bits.stateNum.poke((entryCount + 1).U)
    dut.io.descriptor.bits.nodeCount.poke((2 * entryCount - 1).U)
    dut.io.descriptor.bits.rootIndex.poke((2 * entryCount - 2).U)
    dut.io.descriptor.bits.metadata.poke(0.U)
    dut.io.descriptor.valid.poke(true.B)
    while (!dut.io.descriptor.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)
  }

  behavior of "SparseWideHuffmanArtifactPhaseScheduler"

  it should "share one artifact set across all phases for UInt16 symbols" in {
    test(new SparseWideHuffmanArtifactPhaseScheduler(
      symbolBits = 16,
      maxFrameSymbols = 16,
      maxCodeEntries = 8,
      maxCodeBits = 7,
      metadataBits = 32,
      validateTreeTraversal = true,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      dut.clock.step()

      val histogram = Vector((300, 2), (4097, 1), (65000, 1))
      val codebook = Vector((300, 0, 1), (4097, 2, 2), (65000, 3, 2))
      val nodes = Vector(
        TreeNode(terminal = true, symbol = 300),
        TreeNode(terminal = true, symbol = 4097),
        TreeNode(terminal = true, symbol = 65000),
        TreeNode(terminal = false, left = 0, right = 1),
        TreeNode(terminal = false, left = 3, right = 2))
      val symbols = Vector(300, 4097, 65000, 300)
      val expectedPreorder = Vector(4, 3, 0, 1, 2)
      val expectedBits = Vector(0, 1, 0, 1, 1, 0)

      sendDescriptor(dut, 17, symbols.size, codebook.size)

      var histogramPending: Option[Int] = None
      var codebookPending: Option[Int] = None
      var entropyBits: Option[Int] = None
      var cycles = 0
      while (entropyBits.isEmpty && cycles < 1000) {
        dut.io.histogramIn.valid.poke(histogramPending.nonEmpty.B)
        histogramPending.foreach { index =>
          val (symbol, frequency) = histogram(index)
          dut.io.histogramIn.bits.index.poke(index.U)
          dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
          dut.io.histogramIn.bits.entry.frequency.poke(frequency.U)
          dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
          dut.io.histogramIn.bits.frameEnd.poke(
            (index == histogram.size - 1).B)
        }
        dut.io.codebookIn.valid.poke(codebookPending.nonEmpty.B)
        codebookPending.foreach { index =>
          val (symbol, code, length) = codebook(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke(
            (index == codebook.size - 1).B)
        }
        val histogramRequest = dut.io.histogramRead.valid.peekBoolean()
        val histogramAddress = dut.io.histogramRead.bits.peek().litValue.toInt
        val histogramResponse = dut.io.histogramIn.valid.peekBoolean() &&
          dut.io.histogramIn.ready.peekBoolean()
        val codebookRequest = dut.io.codebookRead.valid.peekBoolean()
        val codebookAddress = dut.io.codebookRead.bits.peek().litValue.toInt
        val codebookResponse = dut.io.codebookIn.valid.peekBoolean() &&
          dut.io.codebookIn.ready.peekBoolean()
        val entropyFire = dut.io.entropy.valid.peekBoolean() &&
          dut.io.entropy.ready.peekBoolean()
        if (entropyFire)
          entropyBits = Some(dut.io.entropy.bits.bitCount.peek().litValue.toInt)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (histogramResponse) histogramPending = None
        if (codebookResponse) codebookPending = None
        if (histogramRequest) histogramPending = Some(histogramAddress)
        if (codebookRequest) codebookPending = Some(codebookAddress)
        cycles += 1
      }
      assert(entropyBits.contains(6))

      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.reuse.bits.frameId.poke(17.U)
      dut.io.reuse.bits.encode.poke(true.B)
      dut.io.reuse.valid.poke(true.B)
      while (!dut.io.reuse.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.reuse.valid.poke(false.B)

      var treePending: Option[Int] = None
      val preorder = ArrayBuffer.empty[Int]
      cycles = 0
      while (preorder.size < expectedPreorder.size && cycles < 1000) {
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
        val response = dut.io.treeIn.valid.peekBoolean() &&
          dut.io.treeIn.ready.peekBoolean()
        if (dut.io.tree.valid.peekBoolean() && dut.io.tree.ready.peekBoolean())
          preorder += dut.io.tree.bits.sourceIndex.peek().litValue.toInt
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (response) treePending = None
        if (request) treePending = Some(address)
        cycles += 1
      }
      assert(preorder.toVector == expectedPreorder)

      dut.io.treeIn.valid.poke(false.B)
      codebookPending = None
      val observedBits = ArrayBuffer.empty[Int]
      var symbolIndex = 0
      var completed = false
      cycles = 0
      while ((!completed || observedBits.size < expectedBits.size) &&
          cycles < 5000) {
        dut.io.codebookIn.valid.poke(codebookPending.nonEmpty.B)
        codebookPending.foreach { index =>
          val (symbol, code, length) = codebook(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke(
            (index == codebook.size - 1).B)
        }
        dut.io.symbols.valid.poke((symbolIndex < symbols.size).B)
        dut.io.symbols.bits.symbol.poke(
          symbols(math.min(symbolIndex, symbols.size - 1)).U)
        dut.io.symbols.bits.frameStart.poke((symbolIndex == 0).B)
        dut.io.symbols.bits.frameEnd.poke(
          (symbolIndex == symbols.size - 1).B)
        val request = dut.io.codebookRead.valid.peekBoolean()
        val address = dut.io.codebookRead.bits.peek().litValue.toInt
        val response = dut.io.codebookIn.valid.peekBoolean() &&
          dut.io.codebookIn.ready.peekBoolean()
        val symbolFire = dut.io.symbols.valid.peekBoolean() &&
          dut.io.symbols.ready.peekBoolean()
        if (dut.io.bits.valid.peekBoolean() && dut.io.bits.ready.peekBoolean())
          observedBits += dut.io.bits.bits.bit.peek().litValue.toInt
        if (dut.io.complete.valid.peekBoolean()) {
          dut.io.complete.bits.expect(17.U)
          completed = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (response) codebookPending = None
        if (request) codebookPending = Some(address)
        if (symbolFire) symbolIndex += 1
        cycles += 1
      }
      assert(cycles < 5000)
      assert(symbolIndex == symbols.size)
      assert(observedBits.toVector == expectedBits)
      assert(completed)
      dut.io.busy.expect(false.B)
    }
  }

  it should "complete analysis-only reuse without touching tree or symbols" in {
    test(new SparseWideHuffmanArtifactPhaseScheduler(
      symbolBits = 16,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 8
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.clock.step()
      sendDescriptor(dut, 29, symbolCount = 2, entryCount = 1)

      var histogramPending = false
      var codebookPending = false
      var entropySeen = false
      var cycles = 0
      while (!entropySeen && cycles < 200) {
        dut.io.histogramIn.valid.poke(histogramPending.B)
        dut.io.histogramIn.bits.index.poke(0.U)
        dut.io.histogramIn.bits.entry.symbol.poke(60000.U)
        dut.io.histogramIn.bits.entry.frequency.poke(2.U)
        dut.io.histogramIn.bits.frameStart.poke(true.B)
        dut.io.histogramIn.bits.frameEnd.poke(true.B)
        dut.io.codebookIn.valid.poke(codebookPending.B)
        dut.io.codebookIn.bits.index.poke(0.U)
        dut.io.codebookIn.bits.entry.symbol.poke(60000.U)
        dut.io.codebookIn.bits.entry.code.poke(0.U)
        dut.io.codebookIn.bits.entry.bitLength.poke(1.U)
        dut.io.codebookIn.bits.frameStart.poke(true.B)
        dut.io.codebookIn.bits.frameEnd.poke(true.B)
        val histogramRequest = dut.io.histogramRead.valid.peekBoolean()
        val codebookRequest = dut.io.codebookRead.valid.peekBoolean()
        val histogramResponse = dut.io.histogramIn.valid.peekBoolean() &&
          dut.io.histogramIn.ready.peekBoolean()
        val codebookResponse = dut.io.codebookIn.valid.peekBoolean() &&
          dut.io.codebookIn.ready.peekBoolean()
        if (dut.io.entropy.valid.peekBoolean()) {
          dut.io.entropy.bits.bitCount.expect(2.U)
          entropySeen = true
        }
        dut.clock.step()
        if (histogramResponse) histogramPending = false
        if (codebookResponse) codebookPending = false
        if (histogramRequest) histogramPending = true
        if (codebookRequest) codebookPending = true
        cycles += 1
      }
      assert(entropySeen)

      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.reuse.bits.frameId.poke(29.U)
      dut.io.reuse.bits.encode.poke(false.B)
      dut.io.reuse.valid.poke(true.B)
      while (!dut.io.reuse.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.reuse.valid.poke(false.B)
      dut.io.complete.valid.expect(true.B)
      dut.io.complete.bits.expect(29.U)
      dut.io.treeRead.valid.expect(false.B)
      dut.io.symbols.ready.expect(false.B)
      dut.io.busy.expect(false.B)
    }
  }
}
