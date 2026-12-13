/*
 * ReMoZ | characterization | Step2FinalHuffmanConsumerServiceSpec
 *
 * - Measure all three remaining exact Huffman consumer services.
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

/** Closes service evidence for the final addressed Huffman public consumers. */
class Step2FinalHuffmanConsumerServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 final addressed Huffman consumer characterization"

  private final case class Result(sourceType: String, workItems: Int,
      totalCycles: Int, firstOutputCycles: Int, inputSpanCycles: Int,
      outputSpanCycles: Int, serviceRateClass: String, workload: String)
  private final case class Node(terminal: Boolean, symbol: Int = 0,
      left: Int = 0, right: Int = 0)
  private val Nodes = Vector(
    Node(true, 1), Node(true, 2), Node(true, 3),
    Node(false, left = 0, right = 1),
    Node(false, left = 3, right = 2))
  private val Entries = Vector((1, 0, 1), (2, 2, 2), (3, 3, 2))
  private val Symbols = Vector(1, 2, 3, 1)
  private val ExpectedBits = Vector(0, 1, 0, 1, 1, 0)
  private val annotations = Seq(VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--build-jobs", "1", "--output-split", "0",
      "--output-split-cfuncs", "0")))

  private def pokeDescriptor(
      frameId: Int,
      frameIdPort: UInt,
      symbolCountPort: UInt,
      entryCountPort: UInt,
      symbolOffsetPort: UInt,
      stateNumPort: UInt,
      nodeCountPort: UInt,
      rootIndexPort: UInt,
      metadataPort: UInt): Unit = {
    frameIdPort.poke(frameId.U)
    symbolCountPort.poke(Symbols.size.U)
    entryCountPort.poke(Entries.size.U)
    symbolOffsetPort.poke(1.U)
    stateNumPort.poke(4.U)
    nodeCountPort.poke(Nodes.size.U)
    rootIndexPort.poke(4.U)
    metadataPort.poke(0.U)
  }

  it should "measure all three remaining exact Huffman consumer services" in {
    val results = ArrayBuffer.empty[Result]

    test(new SparseHuffmanTreePreorderAddressed(
      8, 16, 8, metadataBits = 8, validateTraversal = true)) { dut =>
      dut.io.treeRead.ready.poke(true.B)
      dut.io.treeIn.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      pokeDescriptor(1, dut.io.descriptor.bits.frameId,
        dut.io.descriptor.bits.symbolCount, dut.io.descriptor.bits.entryCount,
        dut.io.descriptor.bits.symbolOffset, dut.io.descriptor.bits.stateNum,
        dut.io.descriptor.bits.nodeCount, dut.io.descriptor.bits.rootIndex,
        dut.io.descriptor.bits.metadata)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.descriptor.valid.poke(false.B)
      var pending = Option.empty[Int]
      val expectedOrder = Vector(4, 3, 0, 1, 2)
      var received = 0; var first = 0
      while (received < 5 && cycles < 256) {
        dut.io.treeIn.valid.poke(pending.nonEmpty.B)
        pending.foreach { index =>
          val node = Nodes(index)
          dut.io.treeIn.bits.index.poke(index.U)
          dut.io.treeIn.bits.node.terminal.poke(node.terminal.B)
          dut.io.treeIn.bits.node.symbol.poke(node.symbol.U)
          dut.io.treeIn.bits.node.leftValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.leftIndex.poke(node.left.U)
          dut.io.treeIn.bits.node.rightValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.rightIndex.poke(node.right.U)
          dut.io.treeIn.bits.frameStart.poke((index == 0).B)
          dut.io.treeIn.bits.frameEnd.poke((index == 4).B)
        }
        val request = if (dut.io.treeRead.valid.peekBoolean())
          Some(dut.io.treeRead.bits.peek().litValue.toInt) else None
        val response = pending.nonEmpty && dut.io.treeIn.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.sourceIndex.expect(expectedOrder(received).U)
          received += 1
        }
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (response) pending = None
        request.foreach { address => assert(pending.isEmpty); pending = Some(address) }
      }
      assert(received == 5 && pending.isEmpty)
      results += Result("SparseHuffmanTreePreorderAddressed", 5, cycles,
        first, 5, 5, "addressed-root-left-right-tree-service",
        "one exact five-node retained creation-order tree")
    }

    test(new SparseHuffmanPrefixEncoderSparseLookupReadClient(
      8, 16, 8, 8, metadataBits = 8, validateCodebook = false))
      .withAnnotations(annotations) { dut =>
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      pokeDescriptor(2, dut.io.descriptor.bits.frameId,
        dut.io.descriptor.bits.symbolCount, dut.io.descriptor.bits.entryCount,
        dut.io.descriptor.bits.symbolOffset, dut.io.descriptor.bits.stateNum,
        dut.io.descriptor.bits.nodeCount, dut.io.descriptor.bits.rootIndex,
        dut.io.descriptor.bits.metadata)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.descriptor.valid.poke(false.B)
      var pending = Option.empty[Int]; var served = 0
      while (served < 3 && cycles < 256) {
        dut.io.codebookIn.valid.poke(pending.nonEmpty.B)
        pending.foreach { index =>
          val (symbol, code, length) = Entries(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke((index == 2).B)
        }
        val request = if (dut.io.codebookRead.valid.peekBoolean())
          Some(dut.io.codebookRead.bits.peek().litValue.toInt) else None
        val response = pending.nonEmpty && dut.io.codebookIn.ready.peekBoolean()
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (response) { pending = None; served += 1 }
        request.foreach { address => assert(pending.isEmpty); pending = Some(address) }
      }
      dut.io.codebookIn.valid.poke(false.B)
      var sent = 0; var received = 0; var first = 0
      while (received < ExpectedBits.size && cycles < 512) {
        dut.io.in.valid.poke((sent < Symbols.size).B)
        if (sent < Symbols.size) {
          dut.io.in.bits.symbol.poke(Symbols(sent).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == 3).B)
        }
        val inputFire = sent < 4 && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.bit.expect((ExpectedBits(received) != 0).B)
          received += 1
        }
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (inputFire) sent += 1
      }
      assert(served == 3 && sent == 4 && received == 6)
      results += Result(
        "SparseHuffmanPrefixEncoderSparseLookupReadClient", 4, cycles,
        first, 3 + 4, 6,
        "addressed-sparse-codebook-load-plus-prefix-service",
        "one retained three-entry codebook encoding four symbols")
    }

    test(new SparseWideHuffmanArtifactPhaseScheduler(
      8, 16, 8, 8, metadataBits = 8,
      validateTreeTraversal = false, validateCodebook = false))
      .withAnnotations(annotations) { dut =>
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
      pokeDescriptor(3, dut.io.descriptor.bits.frameId,
        dut.io.descriptor.bits.symbolCount, dut.io.descriptor.bits.entryCount,
        dut.io.descriptor.bits.symbolOffset, dut.io.descriptor.bits.stateNum,
        dut.io.descriptor.bits.nodeCount, dut.io.descriptor.bits.rootIndex,
        dut.io.descriptor.bits.metadata)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.descriptor.valid.poke(false.B)
      var histPending = Option.empty[Int]; var codePending = Option.empty[Int]
      var entropySeen = false; var first = 0
      while (!entropySeen && cycles < 512) {
        dut.io.histogramIn.valid.poke(histPending.nonEmpty.B)
        histPending.foreach { index =>
          dut.io.histogramIn.bits.index.poke(index.U)
          dut.io.histogramIn.bits.entry.symbol.poke(Entries(index)._1.U)
          dut.io.histogramIn.bits.entry.frequency.poke(
            (if (index == 0) 2 else 1).U)
          dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
          dut.io.histogramIn.bits.frameEnd.poke((index == 2).B)
        }
        dut.io.codebookIn.valid.poke(codePending.nonEmpty.B)
        codePending.foreach { index =>
          val (symbol, code, length) = Entries(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke((index == 2).B)
        }
        val histResponse = histPending.nonEmpty && dut.io.histogramIn.ready.peekBoolean()
        val codeResponse = codePending.nonEmpty && dut.io.codebookIn.ready.peekBoolean()
        val histRequest = if (dut.io.histogramRead.valid.peekBoolean())
          Some(dut.io.histogramRead.bits.peek().litValue.toInt) else None
        val codeRequest = if (dut.io.codebookRead.valid.peekBoolean())
          Some(dut.io.codebookRead.bits.peek().litValue.toInt) else None
        if (dut.io.entropy.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.entropy.bits.bitCount.expect(6.U); entropySeen = true
        }
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (histResponse) histPending = None
        if (codeResponse) codePending = None
        histRequest.foreach(address => histPending = Some(address))
        codeRequest.foreach(address => codePending = Some(address))
      }
      assert(entropySeen)
      dut.io.histogramIn.valid.poke(false.B); dut.io.codebookIn.valid.poke(false.B)
      dut.io.reuse.bits.frameId.poke(3.U); dut.io.reuse.bits.encode.poke(true.B)
      dut.io.reuse.valid.poke(true.B)
      while (!dut.io.reuse.ready.peekBoolean()) { dut.clock.step(); cycles += 1 }
      dut.clock.step(); cycles += 1; dut.io.reuse.valid.poke(false.B)

      var treePending = Option.empty[Int]; var treeSeen = 0
      while (treeSeen < 5 && cycles < 1024) {
        dut.io.treeIn.valid.poke(treePending.nonEmpty.B)
        treePending.foreach { index =>
          val node = Nodes(index)
          dut.io.treeIn.bits.index.poke(index.U)
          dut.io.treeIn.bits.node.terminal.poke(node.terminal.B)
          dut.io.treeIn.bits.node.symbol.poke(node.symbol.U)
          dut.io.treeIn.bits.node.leftValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.leftIndex.poke(node.left.U)
          dut.io.treeIn.bits.node.rightValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.rightIndex.poke(node.right.U)
          dut.io.treeIn.bits.frameStart.poke((index == 0).B)
          dut.io.treeIn.bits.frameEnd.poke((index == 4).B)
        }
        val response = treePending.nonEmpty && dut.io.treeIn.ready.peekBoolean()
        val request = if (dut.io.treeRead.valid.peekBoolean())
          Some(dut.io.treeRead.bits.peek().litValue.toInt) else None
        if (dut.io.tree.valid.peekBoolean()) treeSeen += 1
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (response) treePending = None
        request.foreach(address => treePending = Some(address))
      }
      assert(treeSeen == 5)
      dut.io.treeIn.valid.poke(false.B)

      codePending = None
      var symbolSent = 0; var bitSeen = 0; var completeSeen = false
      while ((!completeSeen || bitSeen < 6) && cycles < 2048) {
        dut.io.codebookIn.valid.poke(codePending.nonEmpty.B)
        codePending.foreach { index =>
          val (symbol, code, length) = Entries(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke((index == 2).B)
        }
        dut.io.symbols.valid.poke((symbolSent < 4).B)
        if (symbolSent < 4) {
          dut.io.symbols.bits.symbol.poke(Symbols(symbolSent).U)
          dut.io.symbols.bits.frameStart.poke((symbolSent == 0).B)
          dut.io.symbols.bits.frameEnd.poke((symbolSent == 3).B)
        }
        val codeResponse = codePending.nonEmpty && dut.io.codebookIn.ready.peekBoolean()
        val codeRequest = if (dut.io.codebookRead.valid.peekBoolean())
          Some(dut.io.codebookRead.bits.peek().litValue.toInt) else None
        val symbolFire = symbolSent < 4 && dut.io.symbols.ready.peekBoolean()
        if (dut.io.bits.valid.peekBoolean()) {
          dut.io.bits.bits.bit.expect((ExpectedBits(bitSeen) != 0).B); bitSeen += 1
        }
        if (dut.io.complete.valid.peekBoolean()) completeSeen = true
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (codeResponse) codePending = None
        codeRequest.foreach(address => codePending = Some(address))
        if (symbolFire) symbolSent += 1
      }
      assert(symbolSent == 4 && bitSeen == 6 && completeSeen)
      results += Result("SparseWideHuffmanArtifactPhaseScheduler", 4,
        cycles, first, 3 + 3 + 5 + 3 + 4, 1 + 5 + 6,
        "entropy-tree-prefix-shared-wide-artifact-service",
        "one retained three-entry wide artifact reused across all phases")
    }

    assert(results.size == 3)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("final_huffman_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_final_huffman_consumer_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
