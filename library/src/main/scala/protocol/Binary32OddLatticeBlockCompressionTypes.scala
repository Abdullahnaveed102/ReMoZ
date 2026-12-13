/*
 * ReMoZ | protocol | Binary32OddLatticeBlockCompressionTypes
 *
 * Starts one independently tagged BOL1 forward block transaction.
 * - Definitions: Binary32OddLatticeBlockCompressionCommand.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * Starts one independently tagged BOL1 forward block transaction.
  *
  * `errorBoundBits` is the exact positive finite nonzero binary32 pattern from
  * the enclosing frame header.  The connected block service retains it for
  * checked candidate construction and for re-derivation at serialization; it
  * is not a host floating-point value and is never silently rounded.
  */
final class Binary32OddLatticeBlockCompressionCommand(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 block compressor capacity must be in [1, 64]"
  )

  val tag = new BlockTag
  val errorBoundBits = UInt(32.W)
}
