/*
 * ReMoZ | coding | SparseHuffmanArtifactProducerStreamedSpec
 *
 * - Stream the exact stable tree and codebook under output stalls.
 * - Preserve creation-index tie ordering in streamed codes.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Verifies exact streamed artifacts, independent output stalls, atomic
  * preflight failure, connected explicit-memory rereads, release, and reuse.
  */
class SparseHuffmanArtifactProducerStreamedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "SparseHuffmanArtifactProducerStreamed"

  private def initializeProducer(
      dut: SparseHuffmanArtifactProducerStreamed
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.histogramIn.valid.poke(false.B)
    dut.io.storeCfg.ready.poke(false.B)
    dut.io.histogramOut.ready.poke(false.B)
    dut.io.treeOut.ready.poke(false.B)
    dut.io.codebookOut.ready.poke(false.B)
  }

  private def sendProducerCfg(
      dut: SparseHuffmanArtifactProducerStreamed,
      frameId: Int,
      symbolCount: Int,
      entryCount: Int,
      symbolOffset: Int,
      stateNum: Int,
      metadata: Int,
      nodeCountOverride: Option[Int] = None
  ): Unit = {
    val nodeCount = nodeCountOverride.getOrElse(2 * entryCount - 1)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(symbolCount.U)
    dut.io.cfg.bits.entryCount.poke(entryCount.U)
    dut.io.cfg.bits.symbolOffset.poke(symbolOffset.U)
    dut.io.cfg.bits.stateNum.poke(stateNum.U)
    dut.io.cfg.bits.nodeCount.poke(nodeCount.U)
    dut.io.cfg.bits.rootIndex.poke(math.max(0, nodeCount - 1).U)
    dut.io.cfg.bits.metadata.poke(metadata.U)
    dut.io.cfg.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendProducerHistogram(
      dut: SparseHuffmanArtifactProducerStreamed,
      entries: Seq[(Int, Int)]
  ): Unit = {
    for (((symbol, frequency), index) <- entries.zipWithIndex) {
      dut.io.histogramIn.bits.index.poke(index.U)
      dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
      dut.io.histogramIn.bits.entry.frequency.poke(frequency.U)
      dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
      dut.io.histogramIn.bits.frameEnd.poke((index == entries.size - 1).B)
      dut.io.histogramIn.valid.poke(true.B)
      var cycles = 0
      while (!dut.io.histogramIn.ready.peek().litToBoolean && cycles < 200) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200)
      dut.clock.step()
      dut.io.histogramIn.valid.poke(false.B)
    }
  }

  private def waitForProducerError(
      dut: SparseHuffmanArtifactProducerStreamed,
      status: StreamStatus.Type
  ): Unit = {
    var cycles = 0
    while (!dut.io.error.valid.peek().litToBoolean && cycles < 600) {
      dut.io.storeCfg.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 600)
    dut.io.error.bits.expect(status)
    dut.clock.step()
  }

  it should "stream the exact stable tree and codebook under output stalls" in {
    test(new SparseHuffmanArtifactProducerStreamed(
      symbolBits = 7,
      maxFrameSymbols = 16,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 8
    )) { dut =>
      initializeProducer(dut)
      sendProducerCfg(
        dut,
        frameId = 9,
        symbolCount = 8,
        entryCount = 3,
        symbolOffset = 1,
        stateNum = 8,
        metadata = 0x5a
      )
      val histogram = Seq((1, 5), (4, 2), (7, 1))
      sendProducerHistogram(dut, histogram)

      var cycles = 0
      while (!dut.io.storeCfg.valid.peek().litToBoolean && cycles < 400) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 400)
      for (_ <- 0 until 3) {
        dut.io.storeCfg.valid.expect(true.B)
        dut.io.storeCfg.bits.frameId.expect(9.U)
        dut.io.storeCfg.bits.symbolCount.expect(8.U)
        dut.io.storeCfg.bits.entryCount.expect(3.U)
        dut.io.storeCfg.bits.nodeCount.expect(5.U)
        dut.io.storeCfg.bits.rootIndex.expect(4.U)
        dut.io.storeCfg.bits.metadata.expect(0x5a.U)
        dut.clock.step()
      }
      dut.io.storeCfg.ready.poke(true.B)
      dut.clock.step()
      dut.io.storeCfg.ready.poke(false.B)

      for (((symbol, frequency), index) <- histogram.zipWithIndex) {
        for (_ <- 0 until index + 1) {
          dut.io.histogramOut.valid.expect(true.B)
          dut.io.histogramOut.bits.index.expect(index.U)
          dut.io.histogramOut.bits.entry.symbol.expect(symbol.U)
          dut.io.histogramOut.bits.entry.frequency.expect(frequency.U)
          dut.clock.step()
        }
        dut.io.histogramOut.ready.poke(true.B)
        dut.clock.step()
        dut.io.histogramOut.ready.poke(false.B)
      }

      val tree = Seq(
        (true, 1, false, 0, false, 0),
        (true, 4, false, 0, false, 0),
        (true, 7, false, 0, false, 0),
        (false, 0, true, 2, true, 1),
        (false, 0, true, 3, true, 0)
      )
      for (((terminal, symbol, leftValid, left, rightValid, right), index) <-
          tree.zipWithIndex) {
        dut.io.treeOut.valid.expect(true.B)
        dut.io.treeOut.bits.index.expect(index.U)
        dut.io.treeOut.bits.node.terminal.expect(terminal.B)
        dut.io.treeOut.bits.node.symbol.expect(symbol.U)
        dut.io.treeOut.bits.node.leftValid.expect(leftValid.B)
        dut.io.treeOut.bits.node.leftIndex.expect(left.U)
        dut.io.treeOut.bits.node.rightValid.expect(rightValid.B)
        dut.io.treeOut.bits.node.rightIndex.expect(right.U)
        dut.clock.step(index % 2)
        dut.io.treeOut.ready.poke(true.B)
        dut.clock.step()
        dut.io.treeOut.ready.poke(false.B)
      }

      val codebook = Seq((1, 1, 1), (4, 1, 2), (7, 0, 2))
      for (((symbol, code, length), index) <- codebook.zipWithIndex) {
        var walkCycles = 0
        while (!dut.io.codebookOut.valid.peek().litToBoolean &&
            walkCycles < 20) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          walkCycles += 1
        }
        assert(walkCycles < 20)
        dut.io.codebookOut.bits.index.expect(index.U)
        dut.io.codebookOut.bits.entry.symbol.expect(symbol.U)
        dut.io.codebookOut.bits.entry.code.expect(code.U)
        dut.io.codebookOut.bits.entry.bitLength.expect(length.U)
        dut.clock.step(index)
        dut.io.codebookOut.ready.poke(true.B)
        dut.clock.step()
        dut.io.codebookOut.ready.poke(false.B)
      }
      dut.io.busy.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "preserve creation-index tie ordering in streamed codes" in {
    test(new SparseHuffmanArtifactProducerStreamed(
      symbolBits = 4,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 4
    )) { dut =>
      initializeProducer(dut)
      sendProducerCfg(dut, 15, 4, 4, 1, 8, 0)
      sendProducerHistogram(dut, Seq((1, 1), (2, 1), (5, 1), (7, 1)))
      dut.io.storeCfg.ready.poke(true.B)
      dut.io.histogramOut.ready.poke(true.B)
      dut.io.treeOut.ready.poke(true.B)
      dut.io.codebookOut.ready.poke(true.B)

      val expected = Seq((1, 0, 2), (2, 1, 2), (5, 2, 2), (7, 3, 2))
      var codeIndex = 0
      var cycles = 0
      while (codeIndex < expected.size && cycles < 500) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.codebookOut.valid.peek().litToBoolean) {
          val (symbol, code, length) = expected(codeIndex)
          dut.io.codebookOut.bits.index.expect(codeIndex.U)
          dut.io.codebookOut.bits.entry.symbol.expect(symbol.U)
          dut.io.codebookOut.bits.entry.code.expect(code.U)
          dut.io.codebookOut.bits.entry.bitLength.expect(length.U)
          codeIndex += 1
        }
        dut.clock.step()
        cycles += 1
      }
      assert(codeIndex == expected.size)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject malformed or over-depth frames atomically then recover" in {
    test(new SparseHuffmanArtifactProducerStreamed(
      symbolBits = 3,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 1,
      metadataBits = 4
    )) { dut =>
      initializeProducer(dut)

      sendProducerCfg(
        dut, 20, 3, 2, 1, 3, 0, nodeCountOverride = Some(2))
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()

      sendProducerCfg(dut, 21, 2, 2, 1, 3, 0)
      dut.io.histogramIn.bits.index.poke(0.U)
      dut.io.histogramIn.bits.entry.symbol.poke(1.U)
      dut.io.histogramIn.bits.entry.frequency.poke(1.U)
      dut.io.histogramIn.bits.frameStart.poke(false.B)
      dut.io.histogramIn.bits.frameEnd.poke(false.B)
      dut.io.histogramIn.valid.poke(true.B)
      while (!dut.io.histogramIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.storeCfg.valid.expect(false.B)
      dut.clock.step()


      sendProducerCfg(dut, 22, 8, 3, 1, 8, 0)
      sendProducerHistogram(dut, Seq((1, 5), (4, 2), (7, 1)))
      waitForProducerError(dut, StreamStatus.CapacityExceeded)

      sendProducerCfg(dut, 23, 2, 1, 3, 2, 7)
      sendProducerHistogram(dut, Seq((3, 2)))
      dut.io.storeCfg.ready.poke(true.B)
      dut.io.histogramOut.ready.poke(true.B)
      dut.io.treeOut.ready.poke(true.B)
      dut.io.codebookOut.ready.poke(true.B)
      var cycles = 0
      var sawCode = false
      while (!sawCode && cycles < 300) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.codebookOut.valid.peek().litToBoolean) {
          dut.io.codebookOut.bits.entry.symbol.expect(3.U)
          dut.io.codebookOut.bits.entry.code.expect(0.U)
          dut.io.codebookOut.bits.entry.bitLength.expect(1.U)
          sawCode = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawCode)
    }
  }

  behavior of "SparseHuffmanArtifactProducedStore"

  private def initializeStore(
      dut: SparseHuffmanArtifactProducedStore
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.histogramIn.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.histogramRead.valid.poke(false.B)
    dut.io.histogramOut.ready.poke(false.B)
    dut.io.codebookRead.valid.poke(false.B)
    dut.io.codebookOut.ready.poke(false.B)
    dut.io.treeRead.valid.poke(false.B)
    dut.io.treeOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def sendStoreFrame(
      dut: SparseHuffmanArtifactProducedStore,
      frameId: Int,
      entries: Seq[(Int, Int)],
      metadata: Int
  ): Unit = {
    val symbolCount = entries.map(_._2).sum
    val entryCount = entries.size
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(symbolCount.U)
    dut.io.cfg.bits.entryCount.poke(entryCount.U)
    dut.io.cfg.bits.symbolOffset.poke(entries.head._1.U)
    dut.io.cfg.bits.stateNum.poke((entries.last._1 - entries.head._1 + 2).U)
    dut.io.cfg.bits.nodeCount.poke((2 * entryCount - 1).U)
    dut.io.cfg.bits.rootIndex.poke((2 * entryCount - 2).U)
    dut.io.cfg.bits.metadata.poke(metadata.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    for (((symbol, frequency), index) <- entries.zipWithIndex) {
      dut.io.histogramIn.bits.index.poke(index.U)
      dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
      dut.io.histogramIn.bits.entry.frequency.poke(frequency.U)
      dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
      dut.io.histogramIn.bits.frameEnd.poke((index == entryCount - 1).B)
      dut.io.histogramIn.valid.poke(true.B)
      while (!dut.io.histogramIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.histogramIn.valid.poke(false.B)
    }
  }

  private def readCodebook(
      dut: SparseHuffmanArtifactProducedStore,
      index: Int,
      symbol: Int,
      code: Int,
      length: Int
  ): Unit = {
    dut.io.codebookRead.bits.poke(index.U)
    dut.io.codebookRead.valid.poke(true.B)
    while (!dut.io.codebookRead.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.codebookRead.valid.poke(false.B)
    while (!dut.io.codebookOut.valid.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.io.codebookOut.bits.index.expect(index.U)
    dut.io.codebookOut.bits.entry.symbol.expect(symbol.U)
    dut.io.codebookOut.bits.entry.code.expect(code.U)
    dut.io.codebookOut.bits.entry.bitLength.expect(length.U)
    dut.io.codebookOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.codebookOut.ready.poke(false.B)
  }

  private def releaseStore(
      dut: SparseHuffmanArtifactProducedStore,
      frameId: Int
  ): Unit = {
    dut.io.release.bits.poke(frameId.U)
    dut.io.release.valid.poke(true.B)
    while (!dut.io.release.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  it should "write exact artifacts into explicit memory and support reuse" in {
    test(new SparseHuffmanArtifactProducedStore(
      symbolBits = 7,
      maxFrameSymbols = 16,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeStore(dut)
      sendStoreFrame(dut, 31, Seq((1, 5), (4, 2), (7, 1)), 0x33)

      var cycles = 0
      while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 600) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 600)
      dut.io.descriptor.bits.frameId.expect(31.U)
      dut.io.descriptor.bits.entryCount.expect(3.U)
      dut.io.descriptor.bits.nodeCount.expect(5.U)
      dut.io.descriptor.bits.metadata.expect(0x33.U)
      dut.clock.step(2)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)

      readCodebook(dut, 2, 7, 0, 2)
      readCodebook(dut, 0, 1, 1, 1)
      readCodebook(dut, 1, 4, 1, 2)
      releaseStore(dut, 31)

      sendStoreFrame(dut, 32, Seq((3, 2)), 0x44)
      cycles = 0
      while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 400) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 400)
      dut.io.descriptor.bits.frameId.expect(32.U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)
      readCodebook(dut, 0, 3, 0, 1)
      releaseStore(dut, 32)

      cycles = 0
      while (dut.io.busy.peek().litToBoolean && cycles < 30) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30)
    }
  }

  behavior of "SparseHuffmanArtifactProducerStreamed histogram totals"
  it should "reject an aliased histogram total then publish legal frames" in {
    test(new SparseHuffmanArtifactProducerStreamed(
      symbolBits = 3,
      maxFrameSymbols = 5,
      maxCodeEntries = 5,
      maxCodeBits = 7,
      metadataBits = 4
    )) { dut =>
      initializeProducer(dut)

      // True total 21 formerly aliased to declared total 5 in four bits.
      val aliased = Seq((0, 4), (1, 4), (2, 4), (3, 4), (4, 5))
      sendProducerCfg(dut, 40, 5, 5, 0, 6, 0)
      for (((symbol, frequency), index) <- aliased.take(2).zipWithIndex) {
        dut.io.histogramIn.bits.index.poke(index.U)
        dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
        dut.io.histogramIn.bits.entry.frequency.poke(frequency.U)
        dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
        dut.io.histogramIn.bits.frameEnd.poke(
          (index == aliased.size - 1).B)
        dut.io.histogramIn.valid.poke(true.B)
        var waits = 0
        while (!dut.io.histogramIn.ready.peek().litToBoolean && waits < 100) {
          dut.io.storeCfg.valid.expect(false.B)
          dut.clock.step()
          waits += 1
        }
        assert(waits < 100)
        dut.clock.step()
        dut.io.histogramIn.valid.poke(false.B)
      }
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.storeCfg.valid.expect(false.B)
      dut.clock.step()
      for (_ <- 0 until 3) {
        dut.io.storeCfg.valid.expect(false.B)
        dut.clock.step()
      }

      val legal = Seq((0, 1), (1, 1), (2, 1), (3, 1), (4, 1))
      sendProducerCfg(dut, 41, 5, 5, 0, 6, 3)
      sendProducerHistogram(dut, legal)
      var cycles = 0
      while (!dut.io.storeCfg.valid.peek().litToBoolean && cycles < 600) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 600)
      dut.io.storeCfg.bits.frameId.expect(41.U)
      dut.io.storeCfg.bits.symbolCount.expect(5.U)
      dut.io.storeCfg.bits.entryCount.expect(5.U)
      dut.io.storeCfg.ready.poke(true.B)
      dut.io.histogramOut.ready.poke(true.B)
      dut.io.treeOut.ready.poke(true.B)
      dut.io.codebookOut.ready.poke(true.B)
      dut.clock.step()
      cycles = 0
      while (dut.io.busy.peek().litToBoolean && cycles < 300) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 300)

      // Immediate one-symbol reuse proves the rejected prefix left no state.
      sendProducerCfg(dut, 42, 3, 1, 6, 2, 9)
      sendProducerHistogram(dut, Seq((6, 3)))
      var sawCfg = false
      var sawCode = false
      cycles = 0
      while (dut.io.busy.peek().litToBoolean && cycles < 200) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.storeCfg.valid.peek().litToBoolean) {
          dut.io.storeCfg.bits.frameId.expect(42.U)
          sawCfg = true
        }
        if (dut.io.codebookOut.valid.peek().litToBoolean) {
          dut.io.codebookOut.bits.entry.symbol.expect(6.U)
          dut.io.codebookOut.bits.entry.code.expect(0.U)
          dut.io.codebookOut.bits.entry.bitLength.expect(1.U)
          sawCode = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200)
      assert(sawCfg && sawCode)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
