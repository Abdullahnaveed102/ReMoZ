/*
 * ReMoZ | protocol | Sz3EntropyFormatTypes
 *
 * Bounded, format-facing view of SZ3's serialized Huffman tree.
 * - Definitions: Sz3HuffmanTreeMetadata, Sz3HuffmanTreeParseConfig, EntropyByteFrameInfo.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Bounded, format-facing view of SZ3's serialized Huffman tree.
  *
  * Nodes are stored in preorder because that is the order used by SZ3's
  * `L`, `R`, `C`, and `t` arrays. `values` contains the signed 32-bit value
  * written to `C`; leaf values are relative to `symbolOffset`.
  */
class Sz3HuffmanTreeMetadata(
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  require(frameIdBits >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val symbolOffset = UInt(32.W)
  val nodeCount = UInt(log2Ceil(maxNodes + 1).W)
  val halfStateNum = UInt(32.W)
  val left = Vec(maxNodes, UInt(8.W))
  val right = Vec(maxNodes, UInt(8.W))
  val values = Vec(maxNodes, UInt(32.W))
  val terminal = Vec(maxNodes, Bool())
}

/** Supplies frame fields that are not present in SZ3's tree byte record. */
class Sz3HuffmanTreeParseConfig(
    val maxFrameSymbols: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxFrameSymbols >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
}

/**
  * Length contract for the generic MSB-first entropy byte boundary.
  *
  * SZ3 itself stores only `byteCount`; the internal `bitCount` is retained so
  * the standalone inverse adapter can discard final-byte padding exactly.
  */
class EntropyByteFrameInfo(
    val maxBits: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxBits >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val bitCount = UInt(log2Ceil(maxBits + 1).W)
  val byteCount = UInt(log2Ceil(((maxBits + 7) / 8) + 1).W)
}

/** Configuration for unpacking one bounded MSB-first entropy byte stream. */
class EntropyByteUnpackConfig(
    val maxBits: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxBits >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val bitCount = UInt(log2Ceil(maxBits + 1).W)
}

/**
  * Fixed metadata and section lengths for a project-local SZ3 staged payload.
  *
  * The three variable byte sections follow this header in order:
  * unpredictable int32 values, Huffman tree bytes, then entropy bytes.
  */
class Sz3StagedPayloadDescriptor(
    val maxSamples: Int,
    val maxTreeBytes: Int,
    val maxEntropyBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxSamples >= 1)
  require(maxTreeBytes >= 1)
  require(maxEntropyBytes >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val sampleCount = UInt(log2Ceil(maxSamples + 1).W)
  val blockSize = UInt(32.W)
  val interpolationId = UInt(32.W)
  val traversalDirection = UInt(32.W)
  val anchorStride = UInt(64.W)
  val ebAlphaBits = UInt(64.W)
  val ebBetaBits = UInt(64.W)
  val errorBoundBits = UInt(64.W)
  val quantizerRadius = UInt(32.W)
  val unpredictableCount = UInt(log2Ceil(maxSamples + 1).W)
  val treeByteCount = UInt(log2Ceil(maxTreeBytes + 1).W)
  val entropyByteCount = UInt(log2Ceil(maxEntropyBytes + 1).W)
}

/**
  * Explicit boundary around the software/external Zstd stage used by SZ3.
  *
  * No Zstd implementation is implied. `compressedByteCount` covers only the
  * raw Zstd frame exchanged with the external service; the SZ3 wrapper owns
  * the separate eight-byte staged-length prefix described by
  * `stagedByteCount`.
  */
class Sz3ExternalZstdDescriptor(
    val maxStagedBytes: Int,
    val maxCompressedBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxStagedBytes >= 1)
  require(maxCompressedBytes >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val stagedByteCount = UInt(log2Ceil(maxStagedBytes + 1).W)
  val compressedByteCount = UInt(log2Ceil(maxCompressedBytes + 1).W)
}
