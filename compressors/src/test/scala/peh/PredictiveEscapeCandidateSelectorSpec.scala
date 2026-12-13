/*
 * ReMoZ | peh | PredictiveEscapeCandidateSelectorSpec
 *
 * - Select raw, fixed, and Huffman from exact UInt16 payload costs.
 * - Prefer raw on a payload-byte tie.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{PredictiveEscapeMode, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks exact candidate arithmetic, deterministic ties, stalls, and errors. */
class PredictiveEscapeCandidateSelectorSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeCandidateSelector"

  private def pokeAnalysis(
      dut: PredictiveEscapeCandidateSelector,
      sampleCount: Int,
      sideCount: Int,
      leafCount: Int,
      entropyBits: Int,
      frameId: Int = 9
  ): Unit = {
    dut.io.in.bits.frameId.poke(frameId.U)
    dut.io.in.bits.sampleCount.poke(sampleCount.U)
    dut.io.in.bits.sideCount.poke(sideCount.U)
    dut.io.in.bits.entropyBitCount.poke(entropyBits.U)
    dut.io.in.bits.codebook.frameId.poke(frameId.U)
    dut.io.in.bits.codebook.symbolCount.poke(sampleCount.U)
    dut.io.in.bits.codebook.entryCount.poke(leafCount.U)
    for (index <- 0 until 8) {
      dut.io.in.bits.codebook.entries(index).symbol.poke(0.U)
      dut.io.in.bits.codebook.entries(index).code.poke(0.U)
      dut.io.in.bits.codebook.entries(index).bitLength.poke(0.U)
    }
    dut.io.in.bits.tree.frameId.poke(frameId.U)
    dut.io.in.bits.tree.symbolCount.poke(sampleCount.U)
    dut.io.in.bits.tree.symbolOffset.poke(0.U)
    dut.io.in.bits.tree.stateNum.poke(128.U)
    dut.io.in.bits.tree.nodeCount.poke((2 * leafCount - 1).U)
    dut.io.in.bits.tree.rootIndex.poke((2 * leafCount - 2).U)
    for (index <- 0 until 15) {
      dut.io.in.bits.tree.nodes(index).terminal.poke(false.B)
      dut.io.in.bits.tree.nodes(index).symbol.poke(0.U)
      dut.io.in.bits.tree.nodes(index).leftValid.poke(false.B)
      dut.io.in.bits.tree.nodes(index).leftIndex.poke(0.U)
      dut.io.in.bits.tree.nodes(index).rightValid.poke(false.B)
      dut.io.in.bits.tree.nodes(index).rightIndex.poke(0.U)
    }
  }

  private def transact(
      dut: PredictiveEscapeCandidateSelector,
      sampleCount: Int,
      sideCount: Int,
      leafCount: Int,
      entropyBits: Int,
      expectedMode: UInt,
      expectedRaw: Int,
      expectedFixed: Int,
      expectedHuffman: Int,
      expectedSelected: Int
  ): Unit = {
    pokeAnalysis(dut, sampleCount, sideCount, leafCount, entropyBits)
    dut.io.in.valid.poke(true.B)
    dut.io.out.ready.poke(false.B)
    dut.io.out.valid.expect(true.B)
    dut.io.out.bits.decision.mode.expect(expectedMode)
    dut.io.out.bits.decision.rawPayloadBytes.expect(expectedRaw.U)
    dut.io.out.bits.decision.fixedPayloadBytes.expect(expectedFixed.U)
    dut.io.out.bits.decision.huffmanPayloadBytes.expect(expectedHuffman.U)
    dut.io.out.bits.decision.selectedPayloadBytes.expect(expectedSelected.U)
    dut.clock.step(2)
    dut.io.out.bits.decision.selectedPayloadBytes.expect(expectedSelected.U)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    dut.clock.step()
  }

  it should "select raw, fixed, and Huffman from exact UInt16 payload costs" in {
    test(new PredictiveEscapeCandidateSelector(
      16, maxFrameSamples = 64, maxCodeEntries = 8, maxCodeBits = 7)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      transact(dut, 1, 1, 1, 1, PredictiveEscapeMode.raw,
        expectedRaw = 2, expectedFixed = 3, expectedHuffman = 5,
        expectedSelected = 2)
      transact(dut, 8, 0, 8, 24, PredictiveEscapeMode.fixed,
        expectedRaw = 16, expectedFixed = 7, expectedHuffman = 26,
        expectedSelected = 7)
      transact(dut, 64, 0, 2, 64, PredictiveEscapeMode.huffman,
        expectedRaw = 128, expectedFixed = 56, expectedHuffman = 13,
        expectedSelected = 13)
    }
  }

  it should "prefer raw on a payload-byte tie" in {
    test(new PredictiveEscapeCandidateSelector(
      8, maxFrameSamples = 64, maxCodeEntries = 8, maxCodeBits = 7)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      transact(dut, 8, 1, 8, 56, PredictiveEscapeMode.raw,
        expectedRaw = 8, expectedFixed = 8, expectedHuffman = 31,
        expectedSelected = 8)
    }
  }

  it should "consume inconsistent artifact headers and publish no decision" in {
    test(new PredictiveEscapeCandidateSelector(
      16, maxFrameSamples = 64, maxCodeEntries = 8, maxCodeBits = 7)) { dut =>
      dut.io.out.ready.poke(true.B)
      pokeAnalysis(dut, 8, 0, 2, 8)
      dut.io.in.bits.tree.frameId.poke(10.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
    }
  }
}
