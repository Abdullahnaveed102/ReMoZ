/*
 * ReMoZ | protocol | Binary32OddLatticeFrameCompressionTypes
 *
 * Complete runtime command for one scalar-byte BOL1 compression frame.
 * - Definitions: Binary32OddLatticeFrameCompressionConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Complete runtime command for one scalar-byte BOL1 compression frame. */
final class Binary32OddLatticeFrameCompressionConfig(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 frame compression capacity must be in [1, 64]"
  )

  val frame = new FrameCommand
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val errorBoundBits = UInt(32.W)
}
