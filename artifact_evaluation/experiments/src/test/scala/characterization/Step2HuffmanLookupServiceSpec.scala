/*
 * ReMoZ | characterization | Step2HuffmanLookupServiceSpec
 *
 * - Measure five exact direct Huffman services.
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

/** Exact no-stall services for direct Huffman conversion and lookup cores. */
class Step2HuffmanLookupServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 direct Huffman lookup service characterization"

  private final case class Result(sourceType: String, workItems: Int,
      totalCycles: Int, firstOutputCycles: Int, inputSpanCycles: Int,
      outputSpanCycles: Int, serviceRateClass: String, workload: String)
  private final case class Node(terminal: Boolean, symbol: Int = 0,
      left: Int = 0, right: Int = 0)
  private final case class Entry(symbol: Int, code: Int, length: Int)
  private val Entries = Vector(Entry(1, 0, 1), Entry(2, 2, 2), Entry(3, 3, 2))
  private val Symbols = Vector(1, 2, 3, 1)
  private val Bits = Vector(0, 1, 0, 1, 1, 0)
  private val annotations = Seq(VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--build-jobs", "1", "--output-split", "0",
      "--output-split-cfuncs", "0")))

  it should "measure five exact direct Huffman services" in {
    val results = ArrayBuffer.empty[Result]

    test(new HuffmanTreeToCodebookParentTable(8, 16, 8, 8)) { dut =>
      val leaves = Vector.tabulate(8)(index => Node(true, 16 + index))
      val nodes = leaves ++ Vector(
        Node(false, left = 0, right = 1), Node(false, left = 2, right = 3),
        Node(false, left = 4, right = 5), Node(false, left = 6, right = 7),
        Node(false, left = 8, right = 9), Node(false, left = 10, right = 11),
        Node(false, left = 12, right = 13))
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.frameId.poke(1.U)
      dut.io.in.bits.symbolCount.poke(8.U)
      dut.io.in.bits.symbolOffset.poke(16.U)
      dut.io.in.bits.stateNum.poke(9.U)
      dut.io.in.bits.nodeCount.poke(15.U)
      dut.io.in.bits.rootIndex.poke(14.U)
      for (index <- 0 until 15) {
        val node = nodes(index)
        dut.io.in.bits.nodes(index).terminal.poke(node.terminal.B)
        dut.io.in.bits.nodes(index).symbol.poke(node.symbol.U)
        dut.io.in.bits.nodes(index).leftValid.poke((!node.terminal).B)
        dut.io.in.bits.nodes(index).leftIndex.poke(node.left.U)
        dut.io.in.bits.nodes(index).rightValid.poke((!node.terminal).B)
        dut.io.in.bits.nodes(index).rightIndex.poke(node.right.U)
      }
      dut.io.in.valid.poke(true.B); dut.io.in.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peekBoolean() && cycles < 512) {
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
      }
      val first = cycles + 1
      dut.io.out.bits.entryCount.expect(8.U)
      for (index <- 0 until 8) {
        dut.io.out.bits.entries(index).symbol.expect((16 + index).U)
        dut.io.out.bits.entries(index).code.expect(index.U)
        dut.io.out.bits.entries(index).bitLength.expect(3.U)
      }
      dut.clock.step(); cycles += 1
      results += Result("HuffmanTreeToCodebookParentTable", 8, cycles, first,
        1, 1, "parent-table-codebook-conversion-service",
        "one balanced eight-leaf creation-order tree")
    }

    val decodeTree = Vector(
      Node(false, left = 1, right = 2), Node(true, symbol = 3),
      Node(false, left = 3, right = 4), Node(true, symbol = 5),
      Node(false, left = 5, right = 6), Node(true, symbol = 9),
      Node(true, symbol = 12))
    test(new HuffmanTreeMsbByteDecoder(8, 16, 7, 16))
      .withAnnotations(annotations) { dut =>
      dut.io.out.ready.poke(true.B); dut.io.node.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(2.U)
      dut.io.cfg.bits.symbolCount.poke(4.U)
      dut.io.cfg.bits.nodeCount.poke(7.U)
      dut.io.cfg.bits.byteCount.poke(2.U)
      dut.io.cfg.bits.bitCount.poke(9.U)
      dut.io.cfg.valid.poke(true.B); dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.cfg.valid.poke(false.B)
      decodeTree.zipWithIndex.foreach { case (node, index) =>
        dut.io.node.bits.index.poke(index.U)
        dut.io.node.bits.terminal.poke(node.terminal.B)
        dut.io.node.bits.left.poke(node.left.U)
        dut.io.node.bits.right.poke(node.right.U)
        dut.io.node.bits.symbol.poke(node.symbol.U)
        dut.io.node.bits.frameStart.poke((index == 0).B)
        dut.io.node.bits.frameEnd.poke((index == 6).B)
        dut.io.node.valid.poke(true.B); dut.io.node.ready.expect(true.B)
        dut.clock.step(); cycles += 1
      }
      dut.io.node.valid.poke(false.B)
      val bytes = Vector(0x5b, 0x80); val expected = Vector(3, 5, 9, 12)
      var sent = 0; var received = 0; var first = 0
      while (received < 4 && cycles < 256) {
        dut.io.in.valid.poke((sent < 2).B)
        if (sent < 2) {
          dut.io.in.bits.data.poke(bytes(sent).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == 1).B)
        }
        val inputFire = sent < 2 && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.symbol.expect(expected(received).U); received += 1
        }
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (inputFire) sent += 1
      }
      assert(sent == 2 && received == 4)
      results += Result("HuffmanTreeMsbByteDecoder", 4, cycles, first,
        1 + 7 + 2, 4, "tree-load-plus-msb-byte-decode-service",
        "one seven-node tree decoding four symbols from two exact bytes")
    }

    test(new HuffmanPrefixEncoderAddressed(8, 16, 8, 8,
      validateCodebook = false)).withAnnotations(annotations) { dut =>
      dut.io.out.ready.poke(true.B); dut.io.entry.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(3.U)
      dut.io.cfg.bits.symbolCount.poke(4.U)
      dut.io.cfg.bits.entryCount.poke(3.U)
      dut.io.cfg.valid.poke(true.B); dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.cfg.valid.poke(false.B)
      Entries.zipWithIndex.foreach { case (entry, index) =>
        dut.io.entry.bits.index.poke(index.U)
        dut.io.entry.bits.entry.symbol.poke(entry.symbol.U)
        dut.io.entry.bits.entry.code.poke(entry.code.U)
        dut.io.entry.bits.entry.bitLength.poke(entry.length.U)
        dut.io.entry.bits.frameStart.poke((index == 0).B)
        dut.io.entry.bits.frameEnd.poke((index == 2).B)
        dut.io.entry.valid.poke(true.B)
        while (!dut.io.entry.ready.peekBoolean()) { dut.clock.step(); cycles += 1 }
        dut.clock.step(); cycles += 1; dut.io.entry.valid.poke(false.B)
      }
      var sent = 0; var received = 0; var first = 0
      while (received < Bits.size && cycles < 512) {
        dut.io.in.valid.poke((sent < Symbols.size).B)
        if (sent < Symbols.size) {
          dut.io.in.bits.symbol.poke(Symbols(sent).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == 3).B)
        }
        val inputFire = sent < 4 && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.bit.expect((Bits(received) != 0).B); received += 1
        }
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (inputFire) sent += 1
      }
      assert(sent == 4 && received == 6)
      results += Result("HuffmanPrefixEncoderAddressed", 4, cycles, first,
        1 + 3 + 4, 6, "addressed-codebook-load-plus-prefix-service",
        "one three-entry codebook encoding four symbols to six bits")
    }

    test(new HuffmanPrefixEncoderSparseLookup(8, 16, 8, 8,
      validateCodebook = false)).withAnnotations(annotations) { dut =>
      dut.io.out.ready.poke(true.B); dut.io.entry.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(4.U)
      dut.io.cfg.bits.symbolCount.poke(4.U)
      dut.io.cfg.bits.entryCount.poke(3.U)
      dut.io.cfg.valid.poke(true.B); dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.cfg.valid.poke(false.B)
      Entries.zipWithIndex.foreach { case (entry, index) =>
        dut.io.entry.bits.index.poke(index.U)
        dut.io.entry.bits.entry.symbol.poke(entry.symbol.U)
        dut.io.entry.bits.entry.code.poke(entry.code.U)
        dut.io.entry.bits.entry.bitLength.poke(entry.length.U)
        dut.io.entry.bits.frameStart.poke((index == 0).B)
        dut.io.entry.bits.frameEnd.poke((index == 2).B)
        dut.io.entry.valid.poke(true.B)
        while (!dut.io.entry.ready.peekBoolean()) { dut.clock.step(); cycles += 1 }
        dut.clock.step(); cycles += 1; dut.io.entry.valid.poke(false.B)
      }
      var sent = 0; var received = 0; var first = 0
      while (received < Bits.size && cycles < 512) {
        dut.io.in.valid.poke((sent < Symbols.size).B)
        if (sent < Symbols.size) {
          dut.io.in.bits.symbol.poke(Symbols(sent).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == 3).B)
        }
        val inputFire = sent < 4 && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.bit.expect((Bits(received) != 0).B); received += 1
        }
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (inputFire) sent += 1
      }
      assert(sent == 4 && received == 6)
      results += Result("HuffmanPrefixEncoderSparseLookup", 4, cycles, first,
        1 + 3 + 4, 6, "sparse-wide-codebook-prefix-service",
        "one three-entry sparse codebook encoding four symbols to six bits")
    }

    test(new HuffmanPrefixDecoderSparseLookup(8, 16, 8, 8,
      validateCodebook = false)).withAnnotations(annotations) { dut =>
      dut.io.out.ready.poke(true.B); dut.io.entry.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(5.U)
      dut.io.cfg.bits.symbolCount.poke(4.U)
      dut.io.cfg.bits.entryCount.poke(3.U)
      dut.io.cfg.valid.poke(true.B); dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); var cycles = 1; dut.io.cfg.valid.poke(false.B)
      Entries.zipWithIndex.foreach { case (entry, index) =>
        dut.io.entry.bits.index.poke(index.U)
        dut.io.entry.bits.entry.symbol.poke(entry.symbol.U)
        dut.io.entry.bits.entry.code.poke(entry.code.U)
        dut.io.entry.bits.entry.bitLength.poke(entry.length.U)
        dut.io.entry.bits.frameStart.poke((index == 0).B)
        dut.io.entry.bits.frameEnd.poke((index == 2).B)
        dut.io.entry.valid.poke(true.B)
        while (!dut.io.entry.ready.peekBoolean()) { dut.clock.step(); cycles += 1 }
        dut.clock.step(); cycles += 1; dut.io.entry.valid.poke(false.B)
      }
      var sent = 0; var received = 0; var first = 0
      while (received < Symbols.size && cycles < 512) {
        dut.io.in.valid.poke((sent < Bits.size).B)
        if (sent < Bits.size) {
          dut.io.in.bits.bit.poke((Bits(sent) != 0).B)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Bits.size - 1).B)
        }
        val inputFire = sent < Bits.size && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.symbol.expect(Symbols(received).U); received += 1
        }
        dut.io.error.valid.expect(false.B); dut.clock.step(); cycles += 1
        if (inputFire) sent += 1
      }
      assert(sent == Bits.size && received == Symbols.size)
      results += Result("HuffmanPrefixDecoderSparseLookup", 4, cycles, first,
        1 + 3 + 6, 4, "sparse-wide-codebook-prefix-decode-service",
        "one three-entry sparse codebook decoding six bits to four symbols")
    }

    assert(results.size == 5)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("huffman_lookup_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_huffman_lookup_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
