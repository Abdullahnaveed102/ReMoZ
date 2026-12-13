/*
 * ReMoZ | protocol | EntropyByteStreamTypes
 *
 * Associates a frame identity with a self-terminating entropy-bit stream.
 * - Definitions: EntropyBitPackConfig, EntropyByteCountConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Associates a frame identity with a self-terminating entropy-bit stream.
  *
  * Unlike `EntropyByteUnpackConfig`, this command does not carry a bit count:
  * the paired packer derives the exact count from the accepted `frameEnd`.
  */
class EntropyBitPackConfig(val frameIdBits: Int = 16) extends Bundle {
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
}

/**
  * Supplies the physical byte extent of one MSB-first entropy payload.
  *
  * A prefix decoder obtains the logical symbol count from its codebook. The
  * combination lets it stop at the final symbol and validate all remaining
  * low bits of the final physical byte as zero padding.
  */
class EntropyByteCountConfig(
    val maxBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxBytes >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val byteCount = UInt(log2Ceil(maxBytes + 1).W)
}
