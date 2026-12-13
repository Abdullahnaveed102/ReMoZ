/*
 * ReMoZ | characterization | Step2SparseHuffmanConnectedEntropyServiceSpec
 *
 * - Load artifacts concurrently and return the exact bit count.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.coding.SparseHuffmanArtifactStoredEntropyCounter
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

/** Full-capacity service trace for the addressed store-plus-counter boundary. */
class Step2SparseHuffmanConnectedEntropyServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 connected addressed entropy service"

  it should "load artifacts concurrently and return the exact bit count" in {
    test(new SparseHuffmanArtifactStoredEntropyCounter(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxEntries = 128,
      maxCodeBits = 32,
      metadataBits = 32,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(2000)
      dut.io.cfg.valid.poke(false.B)
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.treeIn.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(93.U)
      dut.io.cfg.bits.symbolCount.poke(4096.U)
      dut.io.cfg.bits.entryCount.poke(128.U)
      dut.io.cfg.bits.symbolOffset.poke(0.U)
      dut.io.cfg.bits.stateNum.poke(64644.U)
      dut.io.cfg.bits.nodeCount.poke(255.U)
      dut.io.cfg.bits.rootIndex.poke(254.U)
      dut.io.cfg.bits.metadata.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var cycles = 1

      // Histogram, codebook, and tree memories have independent write ports.
      // Loading them concurrently exposes the connected boundary's intended
      // service schedule; the 255-node tree is the longest input stream.
      for (index <- 0 until 255) {
        val leaf = index < 128
        dut.io.histogramIn.valid.poke(leaf.B)
        dut.io.codebookIn.valid.poke(leaf.B)
        dut.io.treeIn.valid.poke(true.B)
        if (leaf) {
          val symbol = index * 509
          dut.io.histogramIn.ready.expect(true.B)
          dut.io.histogramIn.bits.index.poke(index.U)
          dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
          dut.io.histogramIn.bits.entry.frequency.poke(32.U)
          dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
          dut.io.histogramIn.bits.frameEnd.poke((index == 127).B)

          dut.io.codebookIn.ready.expect(true.B)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(index.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(7.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke((index == 127).B)
        }

        dut.io.treeIn.ready.expect(true.B)
        dut.io.treeIn.bits.index.poke(index.U)
        dut.io.treeIn.bits.node.terminal.poke(leaf.B)
        dut.io.treeIn.bits.node.symbol.poke(
          (if (leaf) index * 509 else 0).U)
        dut.io.treeIn.bits.node.leftValid.poke((!leaf).B)
        dut.io.treeIn.bits.node.rightValid.poke((!leaf).B)
        // Creation-order-valid skew tree: node 128 joins leaves 0/1;
        // every later node joins the prior internal node with the next leaf.
        val left = if (leaf || index == 128) 0 else index - 1
        val right = if (leaf) 0 else index - 127
        dut.io.treeIn.bits.node.leftIndex.poke(left.U)
        dut.io.treeIn.bits.node.rightIndex.poke(right.U)
        dut.io.treeIn.bits.frameStart.poke((index == 0).B)
        dut.io.treeIn.bits.frameEnd.poke((index == 254).B)

        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.treeIn.valid.poke(false.B)

      var accepted = false
      var firstOutput = 0
      while (!accepted && cycles < 1800) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peekBoolean()) {
          firstOutput = cycles + 1
          dut.io.out.bits.frameId.expect(93.U)
          dut.io.out.bits.symbolCount.expect(4096.U)
          dut.io.out.bits.entryCount.expect(128.U)
          dut.io.out.bits.bitCount.expect((4096 * 7).U)
          accepted = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(accepted, "connected addressed entropy service timed out")

      val root = Paths.get(System.getProperty("user.dir")).getParent
      val output = root.resolve(
        "evaluation/results/step2_sparse_huffman_entropy_connected_service_20260929"
      )
      Files.createDirectories(output)
      val header = Seq(
        "case_name", "source_type", "work_items", "total_cycles",
        "first_output_cycles", "input_span_cycles", "output_span_cycles",
        "service_rate_class", "workload", "work_items_per_cycle"
      ).mkString(",")
      val counterRow = Seq(
        "sparse_huffman_artifact_stored_entropy_counter_uint16_4096x128_step2",
        "SparseHuffmanArtifactStoredEntropyCounter",
        4096, cycles, firstOutput, 255, 1,
        "concurrent-artifact-load-plus-addressed-entropy-scan",
        "one 4096-symbol/128-entry/255-node artifact; concurrent writes; one-cycle reads; output always ready",
        f"${4096.0 / cycles}%.12f"
      ).mkString(",")
      val storeRow = Seq(
        "sparse_huffman_artifact_store_addressed_connected_uint16_4096x128_step2",
        "SparseHuffmanArtifactStoreAddressed",
        4096, cycles, firstOutput, 255, 1,
        "connected-artifact-load-plus-addressed-entropy-scan",
        "one 4096-symbol/128-entry/255-node artifact through explicit-BRAM store and addressed entropy client",
        f"${4096.0 / cycles}%.12f"
      ).mkString(",")
      Files.write(
        output.resolve("cycle_results.csv"),
        s"$header\n$counterRow\n$storeRow\n".getBytes(StandardCharsets.UTF_8)
      )
    }
  }
}
