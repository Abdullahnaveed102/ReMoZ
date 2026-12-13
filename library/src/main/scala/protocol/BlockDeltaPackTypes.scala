/*
 * ReMoZ | protocol | BlockDeltaPackTypes
 *
 * Complete command for the restartable lossless BlockDeltaPack codec.
 * - Definitions: BlockDeltaPackCodecConfig, BlockDeltaPackDecodedHeader,
 *   BlockDeltaPackParseConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Complete command for the restartable lossless BlockDeltaPack codec. */
class BlockDeltaPackCodecConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frame = new FrameCommand
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
}

/** Validated fields recovered from the self-describing `BDP1` header. */
class BlockDeltaPackDecodedHeader(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val elementBits = UInt(7.W)
  val signedData = Bool()
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val sourceItemCount = UInt(64.W)
}

/** Frame identity and runtime block bound supplied to the BDP1 block parser. */
class BlockDeltaPackParseConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frameId = UInt(16.W)
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
}
