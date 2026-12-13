/*
 * ReMoZ | protocol | PositionFlagBitmapTypes
 *
 * Configures one nonempty ordered position-flag bitmap transaction.
 * - Definitions: PositionFlagBitmapConfig, PositionFlagBeat.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Configures one nonempty ordered position-flag bitmap transaction. */
final class PositionFlagBitmapConfig(val maxPositions: Int) extends Bundle {
  require(
    maxPositions >= 1 && maxPositions <= 4096,
    "position-flag bitmap capacity must be in [1, 4096]"
  )

  val positionCount = UInt(log2Ceil(maxPositions + 1).W)
}

/**
  * One Boolean attached to one implicit, source-ordered position.
  *
  * The first and last active positions carry the frame markers.  There is no
  * distinguished meaning for either Boolean value: callers may use the flag
  * for bypass, presence, validity, or another explicitly documented purpose.
  */
final class PositionFlagBeat extends Bundle {
  val flag = Bool()
  val frameStart = Bool()
  val frameEnd = Bool()
}
