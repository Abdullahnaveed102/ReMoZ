/*
 * ReMoZ | peh | PredictiveEscapeCandidateSelector
 *
 * - Input: in (PredictiveEscapeEntropyAnalysis).
 * - Outputs: out (PredictiveEscapeSelectedCandidate), error (StreamStatus).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Computes exact PEH1 raw, fixed, and Huffman payload-section costs.
  *
  * The three modes share one header, so header bytes cancel during selection
  * and are intentionally excluded here. Raw stores every source sample. Fixed
  * stores seven packed bits per dense code plus exact side samples. Huffman
  * stores a preorder tree (one topology byte per node and one symbol byte per
  * leaf), the exact entropy bits rounded once to bytes, and the same side data.
  * Ties prefer raw, then fixed, then Huffman to avoid needless metadata work.
  */
class PredictiveEscapeCandidateSelector(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1)

  private val sampleBytes = sampleBits / 8

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new PredictiveEscapeEntropyAnalysis(
      maxFrameSamples, maxCodeEntries, maxCodeBits)))
    val out = Decoupled(new PredictiveEscapeSelectedCandidate(
      maxFrameSamples, maxCodeEntries, maxCodeBits))
    val error = Valid(StreamStatus())
  })

  val leafCount = io.in.bits.codebook.entryCount
  val expectedNodeCount = (leafCount << 1) - 1.U
  val entropyBits = io.in.bits.entropyBitCount
  val sampleCount = io.in.bits.sampleCount
  val sideCount = io.in.bits.sideCount
  val artifactHeadersValid =
    sampleCount =/= 0.U && sampleCount <= maxFrameSamples.U &&
    sideCount <= sampleCount &&
    io.in.bits.codebook.frameId === io.in.bits.frameId &&
    io.in.bits.tree.frameId === io.in.bits.frameId &&
    io.in.bits.codebook.symbolCount === sampleCount &&
    io.in.bits.tree.symbolCount === sampleCount &&
    leafCount =/= 0.U && leafCount <= maxCodeEntries.U &&
    leafCount <= sampleCount &&
    io.in.bits.tree.nodeCount === expectedNodeCount &&
    entropyBits >= sampleCount &&
    entropyBits <= sampleCount * maxCodeBits.U

  val rawBytesWide = sampleCount.pad(32) * sampleBytes.U
  val denseBitsWide = sampleCount.pad(32) * 7.U
  val fixedDenseBytesWide = (denseBitsWide + 7.U) >> 3
  val sideBytesWide = sideCount.pad(32) * sampleBytes.U
  val fixedBytesWide = fixedDenseBytesWide + sideBytesWide
  // Seven-bit PEH symbols occupy one byte in the exact preorder leaf stream.
  val treeBytesWide = leafCount.pad(32) * 3.U - 1.U
  val entropyBytesWide = (entropyBits.pad(32) + 7.U) >> 3
  val huffmanBytesWide = treeBytesWide + entropyBytesWide + sideBytesWide

  val fixedWins = fixedBytesWide < rawBytesWide
  val bestBeforeHuffman = Mux(fixedWins, fixedBytesWide, rawBytesWide)
  val huffmanWins = huffmanBytesWide < bestBeforeHuffman
  val selectedMode = Mux(
    huffmanWins,
    PredictiveEscapeMode.huffman,
    Mux(fixedWins, PredictiveEscapeMode.fixed, PredictiveEscapeMode.raw))
  val selectedBytes = Mux(
    huffmanWins,
    huffmanBytesWide,
    Mux(fixedWins, fixedBytesWide, rawBytesWide))

  io.out.valid := io.in.valid && artifactHeadersValid
  io.out.bits.analysis := io.in.bits
  io.out.bits.decision.frameId := io.in.bits.frameId
  io.out.bits.decision.mode := selectedMode
  io.out.bits.decision.sampleCount := sampleCount
  io.out.bits.decision.sideCount := sideCount
  io.out.bits.decision.leafCount := leafCount
  io.out.bits.decision.treeByteCount := treeBytesWide(15, 0)
  io.out.bits.decision.entropyBitCount := entropyBits
  io.out.bits.decision.rawPayloadBytes := rawBytesWide(31, 0)
  io.out.bits.decision.fixedPayloadBytes := fixedBytesWide(31, 0)
  io.out.bits.decision.huffmanPayloadBytes := huffmanBytesWide(31, 0)
  io.out.bits.decision.selectedPayloadBytes := selectedBytes(31, 0)

  io.in.ready := Mux(
    io.in.valid && !artifactHeadersValid, true.B, io.out.ready)
  io.error.valid := io.in.fire && !artifactHeadersValid
  io.error.bits := StreamStatus.ProtocolViolation
}

/** Emits the bounded UInt16 PEH1 exact payload selector. */
object EmitPredictiveEscapeCandidateSelectorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeCandidateSelector(
      sampleBits = 16,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    ),
    Array("--target-dir", "build/predictive_escape_candidate_selector_u16")
  )
}
