/*
 * ReMoZ | protocol | FixedInt32ByteTypes
 *
 * Declares the number of scalar 32-bit values in one little-endian byte frame.
 * - Definitions: FixedInt32ByteFrameConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Declares the number of scalar 32-bit values in one little-endian byte frame.
  *
  * A zero count is a valid empty section. Nonempty sections contain exactly
  * four bytes per value and use scalar ByteBeat framing across the whole
  * section rather than restarting the markers for every integer.
  */
class FixedInt32ByteFrameConfig(
    val maxItems: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxItems >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val itemCount = UInt(log2Ceil(maxItems + 1).W)
}
