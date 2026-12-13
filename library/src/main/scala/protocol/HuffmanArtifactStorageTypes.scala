/*
 * ReMoZ | protocol | HuffmanArtifactStorageTypes
 *
 * Minimal command for building and storing sparse-Huffman artifacts directly from an
 * entropy-symbol frame.
 * - Definitions: SparseHuffmanArtifactBuildConfig, SparseHuffmanArtifactStoreConfig,
 *   SparseHuffmanArtifactDescriptor.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Minimal command for building and storing sparse-Huffman artifacts directly
  * from an entropy-symbol frame. Histogram-derived fields are intentionally
  * absent: the connected histogram stage computes them exactly.
  */
class SparseHuffmanArtifactBuildConfig(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeEntries <= (BigInt(1) << symbolBits))
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val metadata = UInt(metadataBits.W)
}

/**
  * Narrow command for one validated sparse-Huffman artifact set.
  *
  * Histogram and codebook entries plus tree nodes follow on independent
  * ordered streams. Metadata is deliberately uninterpreted so a family can
  * retain scalar decisions such as side count or entropy length without
  * widening this generic storage contract.
  */
class SparseHuffmanArtifactStoreConfig(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val entryCount = UInt(log2Ceil(maxCodeEntries + 1).W)
  val symbolOffset = UInt(symbolBits.W)
  val stateNum = UInt((symbolBits + 1).W)
  val nodeCount = UInt(log2Ceil(maxNodes + 1).W)
  val rootIndex = UInt(nodeIndexBits.W)
  val metadata = UInt(metadataBits.W)
}

/** Scalar ownership descriptor published after every artifact stream is full. */
class SparseHuffmanArtifactDescriptor(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val entryCount = UInt(log2Ceil(maxCodeEntries + 1).W)
  val symbolOffset = UInt(symbolBits.W)
  val stateNum = UInt((symbolBits + 1).W)
  val nodeCount = UInt(log2Ceil(maxNodes + 1).W)
  val rootIndex = UInt(nodeIndexBits.W)
  val metadata = UInt(metadataBits.W)
}

/**
  * Post-analysis command for a retained sparse-Huffman artifact set.
  *
  * `encode` selects whether the owner should replay the tree and codebook for
  * payload generation. A false command closes an analysis-only transaction;
  * the parent may then release the physical store immediately. Keeping the
  * command independent of any codec mode makes the scheduler reusable by
  * families whose candidate selectors use different mode encodings.
  */
class SparseHuffmanArtifactReuseCommand(
    val frameIdBits: Int = 16
) extends Bundle {
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val encode = Bool()
}
/**
  * One ordered sparse-histogram entry at the storage boundary.
  *
  * The explicit index and exact markers expose truncation, duplication, and
  * reordering locally instead of relying on a frame-wide vector transaction.
  */
class SparseSymbolFrequencyBeat(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)

  val index = UInt(math.max(1, log2Ceil(maxCodeEntries)).W)
  val entry = new SparseSymbolFrequency(symbolBits, maxFrameSymbols)
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * One ordered creation-order tree node at the storage boundary.
  *
  * This carries the reusable in-memory tree representation. It is distinct
  * from HuffmanDecodeNode, whose child-index and preorder rules describe the
  * serialized decoder input rather than the builder's canonical node order.
  */
class HuffmanTreeNodeBeat(
    val symbolBits: Int,
    val maxCodeEntries: Int
) extends Bundle {
  require(symbolBits >= 1)
  require(maxCodeEntries >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)

  val index = UInt(math.max(1, log2Ceil(maxNodes)).W)
  val node = new HuffmanTreeNode(symbolBits, maxCodeEntries)
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * One node visited in root-left-right order from an addressed creation-order
  * Huffman tree. `sourceIndex` retains the stable builder/store address while
  * `visitIndex` identifies the serialization order. Children in `node` remain
  * creation-order addresses; format clients that only need terminal/symbol
  * information may ignore them.
  */
class HuffmanTreePreorderBeat(
    val symbolBits: Int,
    val maxCodeEntries: Int
) extends Bundle {
  require(symbolBits >= 1)
  require(maxCodeEntries >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))

  val visitIndex = UInt(nodeIndexBits.W)
  val sourceIndex = UInt(nodeIndexBits.W)
  val node = new HuffmanTreeNode(symbolBits, maxCodeEntries)
  val frameStart = Bool()
  val frameEnd = Bool()
}
