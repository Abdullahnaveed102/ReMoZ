/*
 * ReMoZ | protocol | BlockOffsetHuffmanTypes
 *
 * Runtime contract for one bounded BOH1 integer frame.
 * - Definitions: BlockOffsetHuffmanCodecConfig, BlockOffsetHuffmanCandidate.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Runtime contract for one bounded BOH1 integer frame. */
class BlockOffsetHuffmanCodecConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 64)

  val frame = new FrameCommand
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
}

/**
  * Entropy analysis supplied after BOH1's first offset pass.
  *
  * `bounded` is false when the sparse alphabet or code depth exceeded the
  * configured hardware limits. That condition is an ordinary request for the
  * exact raw fallback, not a failed frame.
  */
class BlockOffsetHuffmanCandidate(
    val maxFrameSamples: Int,
    val maxLeaves: Int,
    val maxCodeBits: Int
) extends Bundle {
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxLeaves >= 1 && maxLeaves <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 32)

  val frameId = UInt(16.W)
  val bounded = Bool()
  val leafCount = UInt(log2Ceil(maxLeaves + 1).W)
  val entropyBitCount =
    UInt(log2Ceil(maxFrameSamples * maxCodeBits + 1).W)
}
