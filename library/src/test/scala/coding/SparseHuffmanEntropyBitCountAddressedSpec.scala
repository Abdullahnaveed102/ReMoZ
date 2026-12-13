/*
 * ReMoZ | coding | SparseHuffmanEntropyBitCountAddressedSpec
 *
 * - Count exact addressed pairs under independent stalls.
 * - Reject malformed descriptors and pairs then recover.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Verifies independently stalled addressed reads, exact weighted length,
  * malformed recovery, connected explicit-memory behavior, and frame reuse.
  */
class SparseHuffmanEntropyBitCountAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "SparseHuffmanEntropyBitCountAddressed"

  private def initializeCounter(
      dut: SparseHuffmanEntropyBitCountAddressed
  ): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.histogramRead.ready.poke(false.B)
    dut.io.histogramIn.valid.poke(false.B)
    dut.io.codebookRead.ready.poke(false.B)
    dut.io.codebookIn.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def sendDescriptor(
      dut: SparseHuffmanEntropyBitCountAddressed,
      frameId: Int,
      symbolCount: Int,
      entryCount: Int,
      stateNum: Int = 8
  ): Unit = {
    dut.io.descriptor.bits.frameId.poke(frameId.U)
    dut.io.descriptor.bits.symbolCount.poke(symbolCount.U)
    dut.io.descriptor.bits.entryCount.poke(entryCount.U)
    dut.io.descriptor.bits.symbolOffset.poke(0.U)
    dut.io.descriptor.bits.stateNum.poke(stateNum.U)
    dut.io.descriptor.bits.nodeCount.poke((2 * entryCount - 1).U)
    dut.io.descriptor.bits.rootIndex.poke((2 * entryCount - 2).U)
    dut.io.descriptor.bits.metadata.poke(0.U)
    dut.io.descriptor.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.descriptor.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)
  }

  private def acceptReads(
      dut: SparseHuffmanEntropyBitCountAddressed,
      index: Int,
      histogramDelay: Int,
      codebookDelay: Int
  ): Unit = {
    dut.clock.step(histogramDelay)
    dut.io.histogramRead.ready.poke(true.B)
    while (!dut.io.histogramRead.valid.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.io.histogramRead.bits.expect(index.U)
    dut.clock.step()
    dut.io.histogramRead.ready.poke(false.B)

    dut.clock.step(codebookDelay)
    dut.io.codebookRead.ready.poke(true.B)
    while (!dut.io.codebookRead.valid.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.io.codebookRead.bits.expect(index.U)
    dut.clock.step()
    dut.io.codebookRead.ready.poke(false.B)
  }

  private def sendHistogram(
      dut: SparseHuffmanEntropyBitCountAddressed,
      index: Int,
      symbol: Int,
      frequency: Int,
      entryCount: Int
  ): Unit = {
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

  private def sendCodebook(
      dut: SparseHuffmanEntropyBitCountAddressed,
      index: Int,
      symbol: Int,
      code: Int,
      length: Int,
      entryCount: Int
  ): Unit = {
    dut.io.codebookIn.bits.index.poke(index.U)
    dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
    dut.io.codebookIn.bits.entry.code.poke(code.U)
    dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
    dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
    dut.io.codebookIn.bits.frameEnd.poke((index == entryCount - 1).B)
    dut.io.codebookIn.valid.poke(true.B)
    while (!dut.io.codebookIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.codebookIn.valid.poke(false.B)
  }

  private def waitForError(
      dut: SparseHuffmanEntropyBitCountAddressed,
      expected: StreamStatus.Type
  ): Unit = {
    var cycles = 0
    while (!dut.io.error.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20)
    dut.io.error.bits.expect(expected)
    dut.io.out.valid.expect(false.B)
    dut.clock.step()
  }

  it should "count exact addressed pairs under independent stalls" in {
    test(new SparseHuffmanEntropyBitCountAddressed(
      symbolBits = 7,
      maxFrameSymbols = 16,
      maxEntries = 4,
      maxCodeBits = 8,
      metadataBits = 8
    )) { dut =>
      initializeCounter(dut)
      sendDescriptor(dut, frameId = 9, symbolCount = 8, entryCount = 3)
      val histogram = Seq((1, 5), (4, 2), (7, 1))
      val codebook = Seq((1, 0, 1), (4, 2, 2), (7, 3, 2))

      for (index <- histogram.indices) {
        acceptReads(dut, index, index, 2 - index)
        if ((index & 1) == 0) {
          val (symbol, code, length) = codebook(index)
          sendCodebook(dut, index, symbol, code, length, histogram.size)
          dut.clock.step(index + 1)
          val (histogramSymbol, frequency) = histogram(index)
          sendHistogram(
            dut, index, histogramSymbol, frequency, histogram.size)
        } else {
          val (histogramSymbol, frequency) = histogram(index)
          sendHistogram(
            dut, index, histogramSymbol, frequency, histogram.size)
          dut.clock.step(index + 1)
          val (symbol, code, length) = codebook(index)
          sendCodebook(dut, index, symbol, code, length, histogram.size)
        }
      }

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 30) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30)
      dut.io.out.bits.frameId.expect(9.U)
      dut.io.out.bits.symbolCount.expect(8.U)
      dut.io.out.bits.entryCount.expect(3.U)
      dut.io.out.bits.bitCount.expect(11.U)
      for (_ <- 0 until 4) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.bitCount.expect(11.U)
        dut.io.descriptor.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.descriptor.ready.expect(true.B)
    }
  }

  it should "reject malformed descriptors and pairs then recover" in {
    test(new SparseHuffmanEntropyBitCountAddressed(
      symbolBits = 3,
      maxFrameSymbols = 8,
      maxEntries = 4,
      maxCodeBits = 4,
      metadataBits = 4
    )) { dut =>
      initializeCounter(dut)

      sendDescriptor(
        dut, frameId = 20, symbolCount = 1, entryCount = 1, stateNum = 10)
      waitForError(dut, StreamStatus.UnsupportedConfig)

      sendDescriptor(
        dut, frameId = 21, symbolCount = 2, entryCount = 1, stateNum = 2)
      acceptReads(dut, 0, 0, 0)
      sendHistogram(dut, 0, symbol = 1, frequency = 2, entryCount = 1)
      sendCodebook(
        dut, 0, symbol = 2, code = 0, length = 1, entryCount = 1)
      waitForError(dut, StreamStatus.ProtocolViolation)

      sendDescriptor(
        dut, frameId = 22, symbolCount = 2, entryCount = 1, stateNum = 2)
      acceptReads(dut, 0, 1, 2)
      sendCodebook(
        dut, 0, symbol = 1, code = 0, length = 1, entryCount = 1)
      sendHistogram(dut, 0, symbol = 1, frequency = 2, entryCount = 1)
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.bits.frameId.expect(22.U)
      dut.io.out.bits.bitCount.expect(2.U)
    }
  }

  it should "reject impossible addressed frequencies and recover at the legal maximum" in {
    test(new SparseHuffmanEntropyBitCountAddressed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxEntries = 6,
      maxCodeBits = 8,
      metadataBits = 4
    )) { dut =>
      initializeCounter(dut)

      // A frequency larger than the declared frame count could previously
      // participate in a later accumulator-modulus alias.
      sendDescriptor(
        dut, frameId = 40, symbolCount = 6, entryCount = 6, stateNum = 6)
      acceptReads(dut, 0, 0, 0)
      sendHistogram(dut, 0, symbol = 0, frequency = 31, entryCount = 6)
      waitForError(dut, StreamStatus.ProtocolViolation)
      // The already accepted peer read remains an obligation after failure.
      sendCodebook(
        dut, 0, symbol = 0, code = 0, length = 1, entryCount = 6)
      dut.io.descriptor.ready.expect(true.B)

      // Equality with the declared count is legal, including the maximum
      // weighted result supported by this instance.
      sendDescriptor(
        dut, frameId = 41, symbolCount = 16, entryCount = 1, stateNum = 1)
      acceptReads(dut, 0, 0, 0)
      sendHistogram(dut, 0, symbol = 0, frequency = 16, entryCount = 1)
      sendCodebook(
        dut, 0, symbol = 0, code = 0, length = 8, entryCount = 1)
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.bits.frameId.expect(41.U)
      dut.io.out.bits.symbolCount.expect(16.U)
      dut.io.out.bits.entryCount.expect(1.U)
      dut.io.out.bits.bitCount.expect(128.U)
    }
  }


  it should "drain either delayed peer response before admitting recovery" in {
    test(new SparseHuffmanEntropyBitCountAddressed(
      symbolBits = 3,
      maxFrameSymbols = 8,
      maxEntries = 4,
      maxCodeBits = 4,
      metadataBits = 4
    )) { dut =>
      initializeCounter(dut)

      // Both requests are accepted. A malformed histogram response arrives
      // first, so the outstanding codebook response must be drained rather
      // than becoming a stale response for the next descriptor.
      sendDescriptor(
        dut, frameId = 50, symbolCount = 2, entryCount = 1, stateNum = 2)
      acceptReads(dut, 0, 0, 0)
      sendHistogram(dut, 0, symbol = 1, frequency = 0, entryCount = 1)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.busy.expect(true.B)
      dut.io.descriptor.ready.expect(false.B)
      dut.io.codebookIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.io.busy.expect(true.B)
      dut.io.descriptor.ready.expect(false.B)
      sendCodebook(
        dut, 0, symbol = 1, code = 0, length = 1, entryCount = 1)
      dut.io.error.valid.expect(false.B)
      dut.io.busy.expect(false.B)
      dut.io.descriptor.ready.expect(true.B)

      // Mirror the ordering: a malformed codebook response arrives first and
      // the accepted histogram response is discarded before reopening.
      sendDescriptor(
        dut, frameId = 51, symbolCount = 2, entryCount = 1, stateNum = 2)
      acceptReads(dut, 0, 0, 0)
      sendCodebook(
        dut, 0, symbol = 1, code = 0, length = 0, entryCount = 1)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.busy.expect(true.B)
      dut.io.descriptor.ready.expect(false.B)
      dut.io.histogramIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.io.busy.expect(true.B)
      sendHistogram(dut, 0, symbol = 1, frequency = 2, entryCount = 1)
      dut.io.error.valid.expect(false.B)
      dut.io.busy.expect(false.B)
      dut.io.descriptor.ready.expect(true.B)

      // A complete clean frame proves that neither drained response leaked.
      sendDescriptor(
        dut, frameId = 52, symbolCount = 2, entryCount = 1, stateNum = 2)
      acceptReads(dut, 0, 0, 0)
      sendHistogram(dut, 0, symbol = 1, frequency = 2, entryCount = 1)
      sendCodebook(
        dut, 0, symbol = 1, code = 0, length = 1, entryCount = 1)
      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 20) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20)
      dut.io.out.bits.frameId.expect(52.U)
      dut.io.out.bits.symbolCount.expect(2.U)
      dut.io.out.bits.entryCount.expect(1.U)
      dut.io.out.bits.bitCount.expect(2.U)
    }
  }

  behavior of "SparseHuffmanArtifactStoredEntropyCounter"

  private def initializeStored(
      dut: SparseHuffmanArtifactStoredEntropyCounter
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.histogramIn.valid.poke(false.B)
    dut.io.codebookIn.valid.poke(false.B)
    dut.io.treeIn.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def offer(ready: => Bool, valid: Bool, clock: Clock): Unit = {
    valid.poke(true.B)
    var cycles = 0
    while (!ready.peek().litToBoolean && cycles < 40) {
      clock.step()
      cycles += 1
    }
    assert(cycles < 40)
    clock.step()
    valid.poke(false.B)
  }

  private def loadTwoEntryFrame(
      dut: SparseHuffmanArtifactStoredEntropyCounter,
      frameId: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(5.U)
    dut.io.cfg.bits.entryCount.poke(2.U)
    dut.io.cfg.bits.symbolOffset.poke(1.U)
    dut.io.cfg.bits.stateNum.poke(5.U)
    dut.io.cfg.bits.nodeCount.poke(3.U)
    dut.io.cfg.bits.rootIndex.poke(2.U)
    dut.io.cfg.bits.metadata.poke(3.U)
    offer(dut.io.cfg.ready, dut.io.cfg.valid, dut.clock)

    for (index <- 0 until 2) {
      val symbol = Seq(1, 4)(index)
      val frequency = Seq(2, 3)(index)
      dut.io.histogramIn.bits.index.poke(index.U)
      dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
      dut.io.histogramIn.bits.entry.frequency.poke(frequency.U)
      dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
      dut.io.histogramIn.bits.frameEnd.poke((index == 1).B)
      offer(dut.io.histogramIn.ready, dut.io.histogramIn.valid, dut.clock)

      dut.io.codebookIn.bits.index.poke(index.U)
      dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
      dut.io.codebookIn.bits.entry.code.poke(index.U)
      dut.io.codebookIn.bits.entry.bitLength.poke(1.U)
      dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
      dut.io.codebookIn.bits.frameEnd.poke((index == 1).B)
      offer(dut.io.codebookIn.ready, dut.io.codebookIn.valid, dut.clock)

      dut.io.treeIn.bits.index.poke(index.U)
      dut.io.treeIn.bits.node.terminal.poke(true.B)
      dut.io.treeIn.bits.node.symbol.poke(symbol.U)
      dut.io.treeIn.bits.node.leftValid.poke(false.B)
      dut.io.treeIn.bits.node.leftIndex.poke(0.U)
      dut.io.treeIn.bits.node.rightValid.poke(false.B)
      dut.io.treeIn.bits.node.rightIndex.poke(0.U)
      dut.io.treeIn.bits.frameStart.poke((index == 0).B)
      dut.io.treeIn.bits.frameEnd.poke(false.B)
      offer(dut.io.treeIn.ready, dut.io.treeIn.valid, dut.clock)
    }

    dut.io.treeIn.bits.index.poke(2.U)
    dut.io.treeIn.bits.node.terminal.poke(false.B)
    dut.io.treeIn.bits.node.symbol.poke(0.U)
    dut.io.treeIn.bits.node.leftValid.poke(true.B)
    dut.io.treeIn.bits.node.leftIndex.poke(0.U)
    dut.io.treeIn.bits.node.rightValid.poke(true.B)
    dut.io.treeIn.bits.node.rightIndex.poke(1.U)
    dut.io.treeIn.bits.frameStart.poke(false.B)
    dut.io.treeIn.bits.frameEnd.poke(true.B)
    offer(dut.io.treeIn.ready, dut.io.treeIn.valid, dut.clock)
  }

  it should "connect explicit artifact memory to the counter and reuse it" in {
    test(new SparseHuffmanArtifactStoredEntropyCounter(
      symbolBits = 7,
      maxFrameSymbols = 16,
      maxEntries = 4,
      maxCodeBits = 8,
      metadataBits = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeStored(dut)
      for (frameId <- Seq(31, 32)) {
        loadTwoEntryFrame(dut, frameId)
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 100)
        dut.io.out.bits.frameId.expect(frameId.U)
        dut.io.out.bits.symbolCount.expect(5.U)
        dut.io.out.bits.entryCount.expect(2.U)
        dut.io.out.bits.bitCount.expect(5.U)
        dut.clock.step(3)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
        cycles = 0
        while (dut.io.busy.peek().litToBoolean && cycles < 30) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 30)
      }
    }
  }
}
