/*
 * ReMoZ | peh | PredictiveEscapeEntropyAnalyzerSpec
 *
 * - Produce matching two-leaf artifacts and the exact eight-bit cost.
 * - Reject code-zero/side disagreement before starting entropy work.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Small composition proving that generated artifacts drive the exact selector. */
private class PredictiveEscapeEntropySelectionHarness extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new DenseSideStoredFrame(
      7, 16, 8, 8, frameIdBits = 16,
      metadataBits = PredictiveEscapeStorage.metadataBits(8))))
    val out = Decoupled(new PredictiveEscapeSelectedCandidate(8, 8, 7))
    val error = Valid(StreamStatus())
  })

  private val analyzer = Module(new PredictiveEscapeEntropyAnalyzer(
    16, signedData = false, 8, 8, 7))
  private val selector = Module(new PredictiveEscapeCandidateSelector(
    16, 8, 8, 7))
  analyzer.io.in <> io.in
  selector.io.in <> analyzer.io.out
  io.out <> selector.io.out
  io.error.valid := analyzer.io.error.valid || selector.io.error.valid
  io.error.bits := Mux(
    analyzer.io.error.valid, analyzer.io.error.bits, selector.io.error.bits)
}

/** Verifies PEH1 reuse of sparse histogram/tree/codebook/bit-count modules. */
class PredictiveEscapeEntropyAnalyzerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeEntropyAnalyzer"

  private def pokeFrame(
      dut: PredictiveEscapeEntropyAnalyzer,
      codes: Seq[Int],
      needsSide: Seq[Boolean],
      sideValues: Seq[Int]
  ): Unit = {
    dut.io.in.bits.frameId.poke(17.U)
    dut.io.in.bits.denseCount.poke(codes.size.U)
    dut.io.in.bits.sideCount.poke(sideValues.size.U)
    val restart = math.min(4, codes.size)
    dut.io.in.bits.metadata.poke(((BigInt(restart) << 32) | 1).U)
    for (index <- 0 until 8) {
      dut.io.in.bits.denseData(index).poke(
        (if (index < codes.size) codes(index) else 0).U)
      dut.io.in.bits.denseNeedsSide(index).poke(
        (index < needsSide.size && needsSide(index)).B)
      dut.io.in.bits.sideData(index).poke(
        (if (index < sideValues.size) sideValues(index) else 0).U)
    }
  }

  it should "produce matching two-leaf artifacts and the exact eight-bit cost" in {
    val codes = Seq(0, 64, 64, 64, 64, 64, 64, 64)
    val needsSide = Seq(true) ++ Seq.fill(7)(false)
    test(new PredictiveEscapeEntropyAnalyzer(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 8,
      maxCodeEntries = 8,
      maxCodeBits = 7
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      pokeFrame(dut, codes, needsSide, Seq(1234))
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peekBoolean() && cycles < 2000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 2000)
      dut.io.out.bits.frameId.expect(17.U)
      dut.io.out.bits.sampleCount.expect(8.U)
      dut.io.out.bits.sideCount.expect(1.U)
      dut.io.out.bits.entropyBitCount.expect(8.U)
      dut.io.out.bits.codebook.entryCount.expect(2.U)
      dut.io.out.bits.codebook.entries(0).symbol.expect(0.U)
      dut.io.out.bits.codebook.entries(1).symbol.expect(64.U)
      dut.io.out.bits.codebook.entries(0).bitLength.expect(1.U)
      dut.io.out.bits.codebook.entries(1).bitLength.expect(1.U)
      dut.io.out.bits.tree.nodeCount.expect(3.U)
      dut.clock.step(3)
      dut.io.out.bits.entropyBitCount.expect(8.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject code-zero/side disagreement before starting entropy work" in {
    test(new PredictiveEscapeEntropyAnalyzer(
      16, signedData = false, 8, 8, 7)) { dut =>
      dut.io.out.ready.poke(true.B)
      pokeFrame(dut, Seq(0, 64), Seq(false, false), Seq.empty)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
      dut.io.busy.expect(false.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
    }
  }

  it should "feed generated artifacts directly into exact Huffman selection" in {
    val codes = Seq(0, 64, 64, 64, 64, 64, 64, 64)
    test(new PredictiveEscapeEntropySelectionHarness) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.in.bits.frameId.poke(17.U)
      dut.io.in.bits.denseCount.poke(8.U)
      dut.io.in.bits.sideCount.poke(1.U)
      dut.io.in.bits.metadata.poke(((BigInt(4) << 32) | 1).U)
      for (index <- 0 until 8) {
        dut.io.in.bits.denseData(index).poke(codes(index).U)
        dut.io.in.bits.denseNeedsSide(index).poke((index == 0).B)
        dut.io.in.bits.sideData(index).poke((if (index == 0) 1234 else 0).U)
      }
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peekBoolean() && cycles < 2000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 2000)
      dut.io.out.bits.decision.mode.expect(PredictiveEscapeMode.huffman)
      dut.io.out.bits.decision.rawPayloadBytes.expect(16.U)
      dut.io.out.bits.decision.fixedPayloadBytes.expect(9.U)
      dut.io.out.bits.decision.treeByteCount.expect(5.U)
      dut.io.out.bits.decision.entropyBitCount.expect(8.U)
      dut.io.out.bits.decision.huffmanPayloadBytes.expect(8.U)
      dut.io.out.bits.decision.selectedPayloadBytes.expect(8.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
