/*
 * ReMoZ | protocol | HuffmanEntropyTypes
 *
 * Exact encoded-length result for a sparse histogram/codebook pair.
 * - Definitions: SparseHuffmanEntropyBitCountResult.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Exact encoded-length result for a sparse histogram/codebook pair.
  *
  * The bit count is the sum of frequency times bitLength over the canonical
  * active prefix. Keeping this result format-neutral lets any bounded
  * prefix-code composition decide storage sizes before symbol replay.
  */
class SparseHuffmanEntropyBitCountResult(
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxFrameSymbols >= 1)
  require(maxFrameSymbols <= Int.MaxValue - 1)
  require(maxEntries >= 1 && maxEntries <= maxFrameSymbols)
  require(maxCodeBits >= 1)
  require(maxCodeBits <= Int.MaxValue - 1)
  require(BigInt(maxFrameSymbols) * maxCodeBits <= Int.MaxValue - 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val entryCount = UInt(log2Ceil(maxEntries + 1).W)
  val bitCount =
    UInt(log2Ceil(maxFrameSymbols * maxCodeBits + 1).W)
}
