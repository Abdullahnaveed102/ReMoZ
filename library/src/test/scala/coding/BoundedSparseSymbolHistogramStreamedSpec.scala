/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramStreamedSpec
 *
 * - Publish the exact scalar summary and sorted beats under stalls.
 * - Report capacity and marker errors then recover exactly.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Locks the narrow histogram contract, exact ordering, stall stability,
  * malformed-frame recovery, and the complete symbol-to-artifact composition.
  */
class BoundedSparseSymbolHistogramStreamedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "BoundedSparseSymbolHistogramStreamed"

  private def initializeHistogram(
      dut: BoundedSparseSymbolHistogramStreamed
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.summary.ready.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def configureHistogram(
      dut: BoundedSparseSymbolHistogramStreamed,
      frameId: Int,
      count: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(count.U)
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

  private def sendSymbols(
      dut: BoundedSparseSymbolHistogramStreamed,
      values: Seq[Int]
  ): Unit = {
    values.zipWithIndex.foreach { case (value, index) =>
      dut.io.in.bits.symbol.poke(value.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
      dut.io.in.valid.poke(true.B)
      var cycles = 0
      while (!dut.io.in.ready.peek().litToBoolean && cycles < 2000) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 2000)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
  }

  private def waitForSummaryOrError(
      dut: BoundedSparseSymbolHistogramStreamed,
      limit: Int = 3000
  ): Unit = {
    var cycles = 0
    while (!dut.io.summary.valid.peek().litToBoolean &&
        !dut.io.error.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit)
  }

  private def consumeHistogram(
      dut: BoundedSparseSymbolHistogramStreamed,
      expected: Seq[(Int, Int)]
  ): Unit = {
    dut.io.summary.ready.poke(true.B)
    dut.clock.step()
    dut.io.summary.ready.poke(false.B)

    expected.zipWithIndex.foreach { case ((symbol, frequency), index) =>
      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.out.bits.index.expect(index.U)
      dut.io.out.bits.entry.symbol.expect(symbol.U)
      dut.io.out.bits.entry.frequency.expect(frequency.U)
      dut.io.out.bits.frameStart.expect((index == 0).B)
      dut.io.out.bits.frameEnd.expect((index == expected.size - 1).B)

      // A reserved beat must stay stable until accepted.
      dut.clock.step(index + 1)
      dut.io.out.bits.index.expect(index.U)
      dut.io.out.bits.entry.symbol.expect(symbol.U)
      dut.io.out.bits.entry.frequency.expect(frequency.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
    }
  }

  it should "publish the exact scalar summary and sorted beats under stalls" in {
    test(new BoundedSparseSymbolHistogramStreamed(
      symbolBits = 8,
      maxFrameSymbols = 16,
      maxEntries = 8
    )) { dut =>
      initializeHistogram(dut)
      val values = Seq(5, 1, 5, 3, 1, 2)
      configureHistogram(dut, frameId = 17, values.size)
      sendSymbols(dut, values)
      waitForSummaryOrError(dut)

      dut.io.error.valid.expect(false.B)
      for (_ <- 0 until 4) {
        dut.io.summary.valid.expect(true.B)
        dut.io.summary.bits.frameId.expect(17.U)
        dut.io.summary.bits.symbolCount.expect(6.U)
        dut.io.summary.bits.entryCount.expect(4.U)
        dut.io.summary.bits.symbolOffset.expect(1.U)
        dut.io.summary.bits.stateNum.expect(6.U)
        dut.clock.step()
      }

      consumeHistogram(dut, Seq((1, 2), (2, 1), (3, 1), (5, 2)))
      dut.io.busy.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "report capacity and marker errors then recover exactly" in {
    test(new BoundedSparseSymbolHistogramStreamed(
      symbolBits = 8,
      maxFrameSymbols = 8,
      maxEntries = 3
    )) { dut =>
      initializeHistogram(dut)

      configureHistogram(dut, frameId = 20, count = 0)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()

      configureHistogram(dut, frameId = 21, count = 4)
      sendSymbols(dut, Seq(1, 2, 3, 4))
      waitForSummaryOrError(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.io.summary.valid.expect(false.B)
      dut.clock.step()

      configureHistogram(dut, frameId = 22, count = 1)
      dut.io.in.bits.symbol.poke(4.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      configureHistogram(dut, frameId = 23, count = 3)
      sendSymbols(dut, Seq(9, 9, 1))
      waitForSummaryOrError(dut)
      dut.io.error.valid.expect(false.B)
      dut.io.summary.bits.frameId.expect(23.U)
      dut.io.summary.bits.entryCount.expect(2.U)
      dut.io.summary.bits.symbolOffset.expect(1.U)
      dut.io.summary.bits.stateNum.expect(10.U)
      consumeHistogram(dut, Seq((1, 1), (9, 2)))
      dut.io.busy.expect(false.B)
    }
  }

  it should "support exact dictionary capacity and the one-symbol state rule" in {
    test(new BoundedSparseSymbolHistogramStreamed(
      symbolBits = 4,
      maxFrameSymbols = 8,
      maxEntries = 4
    )) { dut =>
      initializeHistogram(dut)

      configureHistogram(dut, frameId = 24, count = 4)
      sendSymbols(dut, Seq(7, 1, 5, 3))
      waitForSummaryOrError(dut)
      dut.io.summary.bits.entryCount.expect(4.U)
      dut.io.summary.bits.symbolOffset.expect(1.U)
      dut.io.summary.bits.stateNum.expect(8.U)
      consumeHistogram(dut, Seq((1, 1), (3, 1), (5, 1), (7, 1)))

      configureHistogram(dut, frameId = 25, count = 3)
      sendSymbols(dut, Seq(6, 6, 6))
      waitForSummaryOrError(dut)
      dut.io.summary.bits.entryCount.expect(1.U)
      dut.io.summary.bits.symbolOffset.expect(6.U)
      dut.io.summary.bits.stateNum.expect(2.U)
      consumeHistogram(dut, Seq((6, 3)))
    }
  }

  behavior of "SparseHuffmanSymbolStreamArtifactStore"

  private def initializeArtifactStore(
      dut: SparseHuffmanSymbolStreamArtifactStore
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.histogramRead.valid.poke(false.B)
    dut.io.histogramOut.ready.poke(false.B)
    dut.io.codebookRead.valid.poke(false.B)
    dut.io.codebookOut.ready.poke(false.B)
    dut.io.treeRead.valid.poke(false.B)
    dut.io.treeOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def sendArtifactFrame(
      dut: SparseHuffmanSymbolStreamArtifactStore,
      frameId: Int,
      values: Seq[Int],
      metadata: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(values.size.U)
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

    values.zipWithIndex.foreach { case (value, index) =>
      dut.io.in.bits.symbol.poke(value.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
      dut.io.in.valid.poke(true.B)
      cycles = 0
      while (!dut.io.in.ready.peek().litToBoolean && cycles < 1000) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
  }

  private def acceptDescriptor(
      dut: SparseHuffmanSymbolStreamArtifactStore,
      frameId: Int,
      entryCount: Int,
      metadata: Int
  ): Unit = {
    var cycles = 0
    while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 1000) {
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000)
    dut.io.descriptor.bits.frameId.expect(frameId.U)
    dut.io.descriptor.bits.entryCount.expect(entryCount.U)
    dut.io.descriptor.bits.nodeCount.expect((2 * entryCount - 1).U)
    dut.io.descriptor.bits.rootIndex.expect((2 * entryCount - 2).U)
    dut.io.descriptor.bits.metadata.expect(metadata.U)
    dut.clock.step(2)
    dut.io.descriptor.valid.expect(true.B)
    dut.io.descriptor.ready.poke(true.B)
    dut.clock.step()
    dut.io.descriptor.ready.poke(false.B)
  }

  private def readHistogramEntry(
      dut: SparseHuffmanSymbolStreamArtifactStore,
      index: Int,
      symbol: Int,
      frequency: Int
  ): Unit = {
    dut.io.histogramRead.bits.poke(index.U)
    dut.io.histogramRead.valid.poke(true.B)
    while (!dut.io.histogramRead.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.histogramRead.valid.poke(false.B)
    while (!dut.io.histogramOut.valid.peek().litToBoolean) dut.clock.step()
    dut.io.histogramOut.bits.index.expect(index.U)
    dut.io.histogramOut.bits.entry.symbol.expect(symbol.U)
    dut.io.histogramOut.bits.entry.frequency.expect(frequency.U)
    dut.io.histogramOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.histogramOut.ready.poke(false.B)
  }

  private def readCodebookEntry(
      dut: SparseHuffmanSymbolStreamArtifactStore,
      index: Int,
      symbol: Int,
      code: Int,
      length: Int
  ): Unit = {
    dut.io.codebookRead.bits.poke(index.U)
    dut.io.codebookRead.valid.poke(true.B)
    while (!dut.io.codebookRead.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.codebookRead.valid.poke(false.B)
    while (!dut.io.codebookOut.valid.peek().litToBoolean) dut.clock.step()
    dut.io.codebookOut.bits.index.expect(index.U)
    dut.io.codebookOut.bits.entry.symbol.expect(symbol.U)
    dut.io.codebookOut.bits.entry.code.expect(code.U)
    dut.io.codebookOut.bits.entry.bitLength.expect(length.U)
    dut.io.codebookOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.codebookOut.ready.poke(false.B)
  }

  private def releaseArtifact(
      dut: SparseHuffmanSymbolStreamArtifactStore,
      frameId: Int
  ): Unit = {
    dut.io.release.bits.poke(frameId.U)
    dut.io.release.valid.poke(true.B)
    while (!dut.io.release.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  it should "build, retain, reread, release, and reuse exact artifacts" in {
    test(new SparseHuffmanSymbolStreamArtifactStore(
      symbolBits = 7,
      maxFrameSymbols = 16,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeArtifactStore(dut)
      sendArtifactFrame(
        dut, 31, Seq(1, 4, 1, 7, 1, 4, 1, 1), 0x33)
      acceptDescriptor(dut, 31, 3, 0x33)
      dut.io.descriptor.bits.symbolOffset.expect(1.U)
      dut.io.descriptor.bits.stateNum.expect(8.U)

      readHistogramEntry(dut, 2, 7, 1)
      readHistogramEntry(dut, 0, 1, 5)
      readHistogramEntry(dut, 1, 4, 2)
      readCodebookEntry(dut, 2, 7, 0, 2)
      readCodebookEntry(dut, 0, 1, 1, 1)
      readCodebookEntry(dut, 1, 4, 1, 2)
      releaseArtifact(dut, 31)

      sendArtifactFrame(dut, 32, Seq(3, 3), 0x44)
      acceptDescriptor(dut, 32, 1, 0x44)
      dut.io.descriptor.bits.symbolOffset.expect(3.U)
      dut.io.descriptor.bits.stateNum.expect(2.U)
      readCodebookEntry(dut, 0, 3, 0, 1)
      releaseArtifact(dut, 32)

      var cycles = 0
      while (dut.io.busy.peek().litToBoolean && cycles < 30) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
