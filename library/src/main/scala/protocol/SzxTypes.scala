/*
 * ReMoZ | protocol | SzxTypes
 *
 * Complete command for the reference-compatible SZx simple integer path.
 * - Definitions: SzxCodecConfig, SzxDecodedHeader, SzxBlockParseConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Complete command for the reference-compatible SZx simple integer path. */
class SzxCodecConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1)

  val frame     = new FrameCommand
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val quantStep = UInt(32.W)
}

/** Validated fields recovered from the 25-byte SZx simple integer header. */
class SzxDecodedHeader(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1)

  val elementBits     = UInt(7.W)
  val quantStep       = UInt(32.W)
  val blockSize       = UInt(log2Ceil(maxBlockSize + 1).W)
  val sourceItemCount = UInt(64.W)
}

/** Frame identity and validated runtime bound supplied to the SZx block parser. */
class SzxBlockParseConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1)

  val frameId   = UInt(16.W)
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
}
