/*
 * ReMoZ | storage | SparseHuffmanArtifactStoreAddressedSpec
 *
 * - Retain and independently replay exact artifacts under stalls.
 * - Reject malformed streams and recover without leaking artifacts.
 */

package modularhwcomp.storage

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Verifies exact three-stream capture, arbitrary addressed replay, ownership,
  * explicit-memory latency, malformed recovery, and local range protection.
  */
class SparseHuffmanArtifactStoreAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "SparseHuffmanArtifactStoreAddressed"

  private val MaxEntries = 4

  private def initialize(
      dut: SparseHuffmanArtifactStoreAddressed
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.histogramIn.valid.poke(false.B)
    dut.io.codebookIn.valid.poke(false.B)
    dut.io.treeIn.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.histogramRead.valid.poke(false.B)
    dut.io.histogramOut.ready.poke(false.B)
    dut.io.codebookRead.valid.poke(false.B)
    dut.io.codebookOut.ready.poke(false.B)
    dut.io.treeRead.valid.poke(false.B)
    dut.io.treeOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def sendConfig(
      dut: SparseHuffmanArtifactStoreAddressed,
      frameId: Int,
      symbolCount: Int,
      entryCount: Int,
      metadata: Int,
      stateNum: Int = 8,
      nodeCount: Int = -1,
      rootIndex: Int = -1
  ): Unit = {
    val nodes = if (nodeCount >= 0) nodeCount else 2 * entryCount - 1
    val root = if (rootIndex >= 0) rootIndex else nodes - 1
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(symbolCount.U)
    dut.io.cfg.bits.entryCount.poke(entryCount.U)
    dut.io.cfg.bits.symbolOffset.poke(0.U)
    dut.io.cfg.bits.stateNum.poke(stateNum.U)
    dut.io.cfg.bits.nodeCount.poke(nodes.U)
    dut.io.cfg.bits.rootIndex.poke(root.U)
    dut.io.cfg.bits.metadata.poke(metadata.U)
    dut.io.cfg.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendHistogram(
      dut: SparseHuffmanArtifactStoreAddressed,
      index: Int,
      symbol: Int,
      frequency: Int,
      entryCount: Int,
      overrideStart: Option[Boolean] = None,
      overrideEnd: Option[Boolean] = None
  ): Unit = {
    dut.io.histogramIn.bits.index.poke(index.U)
    dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
    dut.io.histogramIn.bits.entry.frequency.poke(frequency.U)
    dut.io.histogramIn.bits.frameStart
      .poke(overrideStart.getOrElse(index == 0).B)
    dut.io.histogramIn.bits.frameEnd
      .poke(overrideEnd.getOrElse(index == entryCount - 1).B)
    dut.io.histogramIn.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.histogramIn.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.histogramIn.valid.poke(false.B)
  }

  private def sendCodebook(
      dut: SparseHuffmanArtifactStoreAddressed,
      index: Int,
      symbol: Int,
      code: Int,
      bitLength: Int,
      entryCount: Int
  ): Unit = {
    dut.io.codebookIn.bits.index.poke(index.U)
    dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
    dut.io.codebookIn.bits.entry.code.poke(code.U)
    dut.io.codebookIn.bits.entry.bitLength.poke(bitLength.U)
    dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
    dut.io.codebookIn.bits.frameEnd.poke((index == entryCount - 1).B)
    dut.io.codebookIn.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.codebookIn.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.codebookIn.valid.poke(false.B)
  }

  private def sendTreeNode(
      dut: SparseHuffmanArtifactStoreAddressed,
      index: Int,
      terminal: Boolean,
      symbol: Int,
      left: Option[Int],
      right: Option[Int],
      nodeCount: Int
  ): Unit = {
    dut.io.treeIn.bits.index.poke(index.U)
    dut.io.treeIn.bits.node.terminal.poke(terminal.B)
    dut.io.treeIn.bits.node.symbol.poke(symbol.U)
    dut.io.treeIn.bits.node.leftValid.poke(left.nonEmpty.B)
    dut.io.treeIn.bits.node.leftIndex.poke(left.getOrElse(0).U)
    dut.io.treeIn.bits.node.rightValid.poke(right.nonEmpty.B)
    dut.io.treeIn.bits.node.rightIndex.poke(right.getOrElse(0).U)
    dut.io.treeIn.bits.frameStart.poke((index == 0).B)
    dut.io.treeIn.bits.frameEnd.poke((index == nodeCount - 1).B)
    dut.io.treeIn.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.treeIn.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.treeIn.valid.poke(false.B)
  }

  private def loadThreeEntryFrame(
      dut: SparseHuffmanArtifactStoreAddressed,
      frameId: Int,
      metadata: Int
  ): Unit = {
    sendConfig(dut, frameId, symbolCount = 5, entryCount = 3, metadata)

    // Independent streams are deliberately interleaved.
    sendHistogram(dut, 0, symbol = 1, frequency = 2, entryCount = 3)
    sendCodebook(dut, 0, symbol = 1, code = 0, bitLength = 1, entryCount = 3)
    sendTreeNode(dut, 0, terminal = true, symbol = 1, None, None, 5)
    sendTreeNode(dut, 1, terminal = true, symbol = 4, None, None, 5)
    sendHistogram(dut, 1, symbol = 4, frequency = 1, entryCount = 3)
    sendCodebook(dut, 1, symbol = 4, code = 2, bitLength = 2, entryCount = 3)
    sendCodebook(dut, 2, symbol = 7, code = 3, bitLength = 2, entryCount = 3)
    sendTreeNode(dut, 2, terminal = true, symbol = 7, None, None, 5)
    sendTreeNode(dut, 3, terminal = false, symbol = 0, Some(1), Some(2), 5)
    sendHistogram(dut, 2, symbol = 7, frequency = 2, entryCount = 3)
    sendTreeNode(dut, 4, terminal = false, symbol = 0, Some(0), Some(3), 5)
  }

  private def acceptDescriptor(
      dut: SparseHuffmanArtifactStoreAddressed,
      frameId: Int,
      metadata: Int
  ): Unit = {
    dut.io.descriptor.valid.expect(true.B)
    dut.io.descriptor.bits.frameId.expect(frameId.U)
    dut.io.descriptor.bits.symbolCount.expect(5.U)
    dut.io.descriptor.bits.entryCount.expect(3.U)
    dut.io.descriptor.bits.nodeCount.expect(5.U)
    dut.io.descriptor.bits.rootIndex.expect(4.U)
    dut.io.descriptor.bits.metadata.expect(metadata.U)
    dut.io.descriptor.ready.poke(true.B)
    dut.clock.step()
    dut.io.descriptor.ready.poke(false.B)
  }

  private def readHistogram(
      dut: SparseHuffmanArtifactStoreAddressed,
      address: Int,
      symbol: Int,
      frequency: Int
  ): Unit = {
    dut.io.histogramRead.bits.poke(address.U)
    dut.io.histogramRead.valid.poke(true.B)
    while (!dut.io.histogramRead.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.histogramRead.valid.poke(false.B)
    while (!dut.io.histogramOut.valid.peek().litToBoolean) {
      dut.clock.step()
    }
    for (_ <- 0 until 2) {
      dut.io.histogramOut.bits.index.expect(address.U)
      dut.io.histogramOut.bits.entry.symbol.expect(symbol.U)
      dut.io.histogramOut.bits.entry.frequency.expect(frequency.U)
      dut.io.histogramOut.bits.frameStart.expect((address == 0).B)
      dut.io.histogramOut.bits.frameEnd.expect((address == 2).B)
      dut.clock.step()
    }
    dut.io.histogramOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.histogramOut.ready.poke(false.B)
  }

  private def readCodebook(
      dut: SparseHuffmanArtifactStoreAddressed,
      address: Int,
      symbol: Int,
      code: Int,
      bitLength: Int
  ): Unit = {
    dut.io.codebookRead.bits.poke(address.U)
    dut.io.codebookRead.valid.poke(true.B)
    while (!dut.io.codebookRead.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.codebookRead.valid.poke(false.B)
    while (!dut.io.codebookOut.valid.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.io.codebookOut.bits.index.expect(address.U)
    dut.io.codebookOut.bits.entry.symbol.expect(symbol.U)
    dut.io.codebookOut.bits.entry.code.expect(code.U)
    dut.io.codebookOut.bits.entry.bitLength.expect(bitLength.U)
    dut.io.codebookOut.bits.frameStart.expect((address == 0).B)
    dut.io.codebookOut.bits.frameEnd.expect((address == 2).B)
    dut.io.codebookOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.codebookOut.ready.poke(false.B)
  }

  private def readTree(
      dut: SparseHuffmanArtifactStoreAddressed,
      address: Int,
      terminal: Boolean,
      symbol: Int,
      left: Option[Int],
      right: Option[Int]
  ): Unit = {
    dut.io.treeRead.bits.poke(address.U)
    dut.io.treeRead.valid.poke(true.B)
    while (!dut.io.treeRead.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.treeRead.valid.poke(false.B)
    while (!dut.io.treeOut.valid.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.io.treeOut.bits.index.expect(address.U)
    dut.io.treeOut.bits.node.terminal.expect(terminal.B)
    dut.io.treeOut.bits.node.symbol.expect(symbol.U)
    dut.io.treeOut.bits.node.leftValid.expect(left.nonEmpty.B)
    dut.io.treeOut.bits.node.leftIndex.expect(left.getOrElse(0).U)
    dut.io.treeOut.bits.node.rightValid.expect(right.nonEmpty.B)
    dut.io.treeOut.bits.node.rightIndex.expect(right.getOrElse(0).U)
    dut.io.treeOut.bits.frameStart.expect((address == 0).B)
    dut.io.treeOut.bits.frameEnd.expect((address == 4).B)
    dut.io.treeOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.treeOut.ready.poke(false.B)
  }

  private def release(
      dut: SparseHuffmanArtifactStoreAddressed,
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

  it should "retain and independently replay exact artifacts under stalls" in {
    test(new SparseHuffmanArtifactStoreAddressed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = MaxEntries,
      maxCodeBits = 3,
      metadataBits = 16,
      frameIdBits = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      loadThreeEntryFrame(dut, frameId = 21, metadata = 0xbeef)

      // No artifact is addressable until descriptor ownership transfers.
      dut.io.histogramRead.valid.poke(true.B)
      dut.io.histogramRead.bits.poke(0.U)
      dut.io.histogramRead.ready.expect(false.B)
      dut.clock.step(2)
      dut.io.histogramRead.valid.poke(false.B)
      acceptDescriptor(dut, frameId = 21, metadata = 0xbeef)

      readHistogram(dut, 2, symbol = 7, frequency = 2)
      readHistogram(dut, 0, symbol = 1, frequency = 2)
      readCodebook(dut, 1, symbol = 4, code = 2, bitLength = 2)
      readCodebook(dut, 0, symbol = 1, code = 0, bitLength = 1)
      readTree(dut, 4, terminal = false, symbol = 0, Some(0), Some(3))
      readTree(dut, 2, terminal = true, symbol = 7, None, None)

      // A stale owner is rejected without destroying the live artifacts.
      dut.io.release.bits.poke(20.U)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      readCodebook(dut, 2, symbol = 7, code = 3, bitLength = 2)

      release(dut, 21)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject malformed streams and recover without leaking artifacts" in {
    test(new SparseHuffmanArtifactStoreAddressed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = MaxEntries,
      maxCodeBits = 3,
      metadataBits = 8,
      frameIdBits = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)

      // Tree cardinality must match a full binary tree and root must be last.
      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.symbolCount.poke(4.U)
      dut.io.cfg.bits.entryCount.poke(2.U)
      dut.io.cfg.bits.symbolOffset.poke(0.U)
      dut.io.cfg.bits.stateNum.poke(8.U)
      dut.io.cfg.bits.nodeCount.poke(4.U)
      dut.io.cfg.bits.rootIndex.poke(3.U)
      dut.io.cfg.bits.metadata.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      // A wrong histogram marker aborts this frame immediately.
      // Full-span builder metadata is maxSymbol-minSymbol+2 = 9 for 3 bits.
      sendConfig(
        dut, 2, symbolCount = 2, entryCount = 2, metadata = 0, stateNum = 9)
      dut.io.histogramIn.bits.index.poke(0.U)
      dut.io.histogramIn.bits.entry.symbol.poke(1.U)
      dut.io.histogramIn.bits.entry.frequency.poke(1.U)
      dut.io.histogramIn.bits.frameStart.poke(false.B)
      dut.io.histogramIn.bits.frameEnd.poke(false.B)
      dut.io.histogramIn.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.descriptor.valid.expect(false.B)

      // A non-right-aligned code is rejected and does not publish state.
      sendConfig(dut, 3, symbolCount = 2, entryCount = 2, metadata = 0)
      dut.io.codebookIn.bits.index.poke(0.U)
      dut.io.codebookIn.bits.entry.symbol.poke(1.U)
      dut.io.codebookIn.bits.entry.code.poke(4.U)
      dut.io.codebookIn.bits.entry.bitLength.poke(2.U)
      dut.io.codebookIn.bits.frameStart.poke(true.B)
      dut.io.codebookIn.bits.frameEnd.poke(false.B)
      dut.io.codebookIn.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      // An internal node cannot point to itself or a future node.
      sendConfig(dut, 4, symbolCount = 2, entryCount = 2, metadata = 0)
      sendTreeNode(dut, 0, terminal = true, symbol = 1, None, None, 3)
      dut.io.treeIn.bits.index.poke(1.U)
      dut.io.treeIn.bits.node.terminal.poke(false.B)
      dut.io.treeIn.bits.node.symbol.poke(0.U)
      dut.io.treeIn.bits.node.leftValid.poke(true.B)
      dut.io.treeIn.bits.node.leftIndex.poke(0.U)
      dut.io.treeIn.bits.node.rightValid.poke(true.B)
      dut.io.treeIn.bits.node.rightIndex.poke(2.U)
      dut.io.treeIn.bits.frameStart.poke(false.B)
      dut.io.treeIn.bits.frameEnd.poke(false.B)
      dut.io.treeIn.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.treeIn.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      // A clean frame after all failures becomes readable.
      loadThreeEntryFrame(dut, frameId = 5, metadata = 0x5a)
      acceptDescriptor(dut, frameId = 5, metadata = 0x5a)

      dut.io.histogramRead.bits.poke(3.U)
      dut.io.histogramRead.valid.poke(true.B)
      dut.io.histogramRead.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.histogramRead.valid.poke(false.B)
      dut.io.histogramOut.valid.expect(false.B)

      dut.io.treeRead.bits.poke(6.U)
      dut.io.treeRead.valid.poke(true.B)
      dut.io.treeRead.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.treeRead.valid.poke(false.B)
      dut.io.treeOut.valid.expect(false.B)

      readHistogram(dut, 1, symbol = 4, frequency = 1)
      readTree(dut, 3, terminal = false, symbol = 0, Some(1), Some(2))
      release(dut, 5)
    }
  }

  it should "register validated codebook writes before publishing artifacts" in {
    test(new SparseHuffmanArtifactStoreAddressed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = MaxEntries,
      maxCodeBits = 3,
      metadataBits = 8,
      frameIdBits = 8,
      useExplicitBlockRam = true,
      registerCodebookWrites = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      loadThreeEntryFrame(dut, frameId = 31, metadata = 0x31)
      acceptDescriptor(dut, frameId = 31, metadata = 0x31)
      readCodebook(dut, 0, symbol = 1, code = 0, bitLength = 1)
      readCodebook(dut, 1, symbol = 4, code = 2, bitLength = 2)
      readCodebook(dut, 2, symbol = 7, code = 3, bitLength = 2)
      release(dut, 31)

      sendConfig(dut, 32, symbolCount = 2, entryCount = 2, metadata = 0)
      dut.io.codebookIn.bits.index.poke(0.U)
      dut.io.codebookIn.bits.entry.symbol.poke(1.U)
      dut.io.codebookIn.bits.entry.code.poke(4.U)
      dut.io.codebookIn.bits.entry.bitLength.poke(2.U)
      dut.io.codebookIn.bits.frameStart.poke(true.B)
      dut.io.codebookIn.bits.frameEnd.poke(false.B)
      dut.io.codebookIn.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      loadThreeEntryFrame(dut, frameId = 33, metadata = 0x33)
      acceptDescriptor(dut, frameId = 33, metadata = 0x33)
      readCodebook(dut, 2, symbol = 7, code = 3, bitLength = 2)
      release(dut, 33)
    }
  }

  it should "preserve the same contract with inferred synchronous memories" in {
    test(new SparseHuffmanArtifactStoreAddressed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = MaxEntries,
      maxCodeBits = 3,
      metadataBits = 8,
      frameIdBits = 8
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      loadThreeEntryFrame(dut, frameId = 9, metadata = 0x39)
      acceptDescriptor(dut, frameId = 9, metadata = 0x39)
      readHistogram(dut, 0, symbol = 1, frequency = 2)
      readCodebook(dut, 2, symbol = 7, code = 3, bitLength = 2)
      readTree(dut, 1, terminal = true, symbol = 4, None, None)
      release(dut, 9)
    }
  }

  it should "reject widened histogram-prefix aliases and recover cleanly" in {
    test(new SparseHuffmanArtifactStoreAddressed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = 6,
      maxCodeBits = 3,
      metadataBits = 8,
      frameIdBits = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)

      // The complete malformed vector [16,16,16,16,8,8] totals 80 but used
      // to alias to the declared 16 in the old six-bit accumulator.
      sendConfig(dut, 40, symbolCount = 16, entryCount = 6, metadata = 0x40)
      sendHistogram(dut, 0, symbol = 0, frequency = 16, entryCount = 6)

      dut.io.histogramIn.bits.index.poke(1.U)
      dut.io.histogramIn.bits.entry.symbol.poke(1.U)
      dut.io.histogramIn.bits.entry.frequency.poke(16.U)
      dut.io.histogramIn.bits.frameStart.poke(false.B)
      dut.io.histogramIn.bits.frameEnd.poke(false.B)
      dut.io.histogramIn.valid.poke(true.B)
      dut.io.histogramIn.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.descriptor.valid.expect(false.B)

      loadThreeEntryFrame(dut, frameId = 41, metadata = 0x41)
      acceptDescriptor(dut, frameId = 41, metadata = 0x41)
      readHistogram(dut, 0, symbol = 1, frequency = 2)
      release(dut, 41)
    }
  }

  it should "accept a histogram prefix equal to the declared maximum" in {
    test(new SparseHuffmanArtifactStoreAddressed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = 6,
      maxCodeBits = 3,
      metadataBits = 8,
      frameIdBits = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      sendConfig(dut, 50, symbolCount = 16, entryCount = 1, metadata = 0x50)
      sendHistogram(dut, 0, symbol = 0, frequency = 16, entryCount = 1)
      sendCodebook(
        dut, 0, symbol = 0, code = 0, bitLength = 1, entryCount = 1)
      sendTreeNode(
        dut, 0, terminal = true, symbol = 0, None, None, nodeCount = 1)

      dut.io.error.valid.expect(false.B)
      dut.io.descriptor.valid.expect(true.B)
      dut.io.descriptor.bits.frameId.expect(50.U)
      dut.io.descriptor.bits.symbolCount.expect(16.U)
      dut.io.descriptor.bits.entryCount.expect(1.U)
      dut.io.descriptor.bits.nodeCount.expect(1.U)
      dut.io.descriptor.bits.rootIndex.expect(0.U)
      dut.io.descriptor.bits.metadata.expect(0x50.U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)
      release(dut, 50)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
