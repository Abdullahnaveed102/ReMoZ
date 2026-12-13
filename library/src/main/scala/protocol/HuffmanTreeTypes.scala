/*
 * ReMoZ | protocol | HuffmanTreeTypes
 *
 * One node in a bounded reusable Huffman tree topology record.
 * - Definitions: HuffmanTreeNode, HuffmanTreeRecord.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** One node in a bounded reusable Huffman tree topology record. */
class HuffmanTreeNode(val symbolBits: Int, val maxCodeEntries: Int)
    extends Bundle {
  require(symbolBits >= 1)
  require(maxCodeEntries >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))

  val terminal   = Bool()
  val symbol     = UInt(symbolBits.W)
  val leftValid  = Bool()
  val leftIndex  = UInt(nodeIndexBits.W)
  val rightValid = Bool()
  val rightIndex = UInt(nodeIndexBits.W)
}

/**
  * Canonical whole-frame Huffman tree in node-creation order.
  *
  * Active nodes occupy the `nodeCount` prefix. `rootIndex` identifies the
  * root, leaves carry absolute symbols, and internal nodes carry two children.
  * `symbolOffset` and `stateNum` preserve the range metadata needed by SZ3-like
  * serializers without making the topology itself format-specific.
  */
class HuffmanTreeRecord(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(frameIdBits >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))

  val frameId      = UInt(frameIdBits.W)
  val symbolCount  = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val symbolOffset = UInt(symbolBits.W)
  val stateNum     = UInt((symbolBits + 1).W)
  val nodeCount    = UInt(log2Ceil(maxNodes + 1).W)
  val rootIndex    = UInt(nodeIndexBits.W)
  val nodes = Vec(
    maxNodes,
    new HuffmanTreeNode(symbolBits, maxCodeEntries)
  )
}
