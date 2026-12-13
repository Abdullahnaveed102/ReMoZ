/*
 * ReMoZ | protocol | PredictiveEscapeTypes
 *
 * Width helpers for preserving PEH1 runtime configuration as opaque metadata.
 * - Methods: restartBits, metadataBits, raw.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Width helpers for preserving PEH1 runtime configuration as opaque metadata. */
object PredictiveEscapeStorage {
  def restartBits(maxFrameSamples: Int): Int = {
    require(maxFrameSamples >= 1)
    log2Ceil(maxFrameSamples + 1)
  }

  def metadataBits(maxFrameSamples: Int): Int =
    32 + restartBits(maxFrameSamples)
}

/** Encoding-mode identifiers used by PEH1 candidate selection. */
object PredictiveEscapeMode {
  def raw: UInt = 0.U(2.W)
  def fixed: UInt = 1.U(2.W)
  def huffman: UInt = 2.U(2.W)
}

/** Validated metadata carried by the fixed 40-byte PEH1 frame header. */
class PredictiveEscapeHeader extends Bundle {
  val mode = UInt(2.W)
  val signedData = Bool()
  val sampleBytes = UInt(3.W)
  val frameId = UInt(16.W)
  val sampleCount = UInt(32.W)
  val errorBound = UInt(32.W)
  val restartInterval = UInt(32.W)
  val sideCount = UInt(32.W)
  val leafCount = UInt(16.W)
  val treeBytes = UInt(16.W)
  val entropyBitCount = UInt(32.W)
  val payloadByteCount = UInt(32.W)
}

/** Frame contract shared by the PEH1 forward and inverse semantic cores. */
class PredictiveEscapeConfig(
    val maxFrameSamples: Int,
    val sampleBits: Int
) extends Bundle {
  require(maxFrameSamples >= 1)
  require(Seq(8, 16, 32).contains(sampleBits))

  val frameId = UInt(16.W)
  val sampleCount = UInt(log2Ceil(maxFrameSamples + 1).W)
  val errorBound = UInt(32.W)
  val restartInterval = UInt(log2Ceil(maxFrameSamples + 1).W)
}

/** Complete PEH1 compressor command with the shared physical frame contract. */
class PredictiveEscapeCodecConfig(
    val maxFrameSamples: Int,
    val sampleBits: Int
) extends Bundle {
  require(maxFrameSamples >= 1)
  require(Seq(8, 16, 32).contains(sampleBits))

  val frame = new FrameCommand
  val errorBound = UInt(32.W)
  val restartInterval = UInt(log2Ceil(maxFrameSamples + 1).W)
}

/**
  * Validated entropy artifacts for one PEH1 dense-code frame.
  *
  * This is an internal composition record rather than a serialized format.
  * Keeping the generic codebook and tree intact lets a later byte encoder use
  * the same artifacts whose exact entropy length drove mode selection.
  */
class PredictiveEscapeEntropyAnalysis(
    val maxFrameSamples: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int
) extends Bundle {
  require(maxFrameSamples >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1)

  val frameId = UInt(16.W)
  val sampleCount = UInt(log2Ceil(maxFrameSamples + 1).W)
  val sideCount = UInt(log2Ceil(maxFrameSamples + 1).W)
  val entropyBitCount =
    UInt(log2Ceil(maxFrameSamples * maxCodeBits + 1).W)
  val codebook = new HuffmanCodebook(
    7, maxFrameSamples, maxCodeEntries, maxCodeBits, frameIdBits = 16)
  val tree = new HuffmanTreeRecord(
    7, maxFrameSamples, maxCodeEntries, frameIdBits = 16)
}

/** Exact section costs and winning mode for one PEH1 frame. */
class PredictiveEscapeCandidateDecision(
    val maxFrameSamples: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int
) extends Bundle {
  require(maxFrameSamples >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeBits >= 1)

  val frameId = UInt(16.W)
  val mode = UInt(2.W)
  val sampleCount = UInt(log2Ceil(maxFrameSamples + 1).W)
  val sideCount = UInt(log2Ceil(maxFrameSamples + 1).W)
  val leafCount = UInt(log2Ceil(maxCodeEntries + 1).W)
  val treeByteCount = UInt(16.W)
  val entropyBitCount =
    UInt(log2Ceil(maxFrameSamples * maxCodeBits + 1).W)
  val rawPayloadBytes = UInt(32.W)
  val fixedPayloadBytes = UInt(32.W)
  val huffmanPayloadBytes = UInt(32.W)
  val selectedPayloadBytes = UInt(32.W)
}

/**
  * Selector output that preserves the artifacts needed by Huffman encoding.
  * Raw and fixed modes ignore the artifacts, but carrying one canonical record
  * avoids rebuilding or silently changing the codebook after cost selection.
  */
class PredictiveEscapeSelectedCandidate(
    val maxFrameSamples: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int
) extends Bundle {
  val decision = new PredictiveEscapeCandidateDecision(
    maxFrameSamples, maxCodeEntries, maxCodeBits)
  val analysis = new PredictiveEscapeEntropyAnalysis(
    maxFrameSamples, maxCodeEntries, maxCodeBits)
}
