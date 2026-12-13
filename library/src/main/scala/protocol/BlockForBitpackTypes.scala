/*
 * ReMoZ | protocol | BlockForBitpackTypes
 *
 * Runtime contract for the exact BFP1 block-min FOR/bitpack baseline.
 * - Definitions: BlockForBitpackCodecConfig, BlockForBitpackParseConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Runtime contract for the exact BFP1 block-min FOR/bitpack baseline.
  *
  * The selected comparison fixes the external block size at the elaborated
  * maximum (64 in the production UInt16 route). Keeping the block size in the
  * command still makes that format choice explicit at the pipeline boundary.
  */
class BlockForBitpackCodecConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frame = new FrameCommand
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
}

/** Metadata supplied to the validating BFP1 body parser after the header. */
class BlockForBitpackParseConfig(
    val maxFrameSamples: Int,
    val maxBlockSize: Int,
    val sampleBits: Int
) extends Bundle {
  require(maxFrameSamples >= 1)
  require(maxBlockSize >= 1)
  require(sampleBits >= 1)

  val frameId = UInt(16.W)
  val sampleCount = UInt(log2Ceil(maxFrameSamples + 1).W)
  val blockCount = UInt(log2Ceil(maxFrameSamples + 1).W)
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val entropyBitCount = UInt(log2Ceil(maxFrameSamples * sampleBits + 1).W)
  val payloadByteCount = UInt(32.W)
}
