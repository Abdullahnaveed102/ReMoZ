/*
 * ReMoZ | protocol | MsbFixedFieldTypes
 *
 * Configures one nonempty fixed-width field frame.
 * - Definitions: MsbFixedFieldConfig, MsbFixedFieldBeat.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Configures one nonempty fixed-width field frame. */
final class MsbFixedFieldConfig(val maxFields: Int) extends Bundle {
  require(maxFields >= 1 && maxFields <= 4096,
    "MSB fixed-field capacity must be in [1, 4096]")

  val fieldCount = UInt(log2Ceil(maxFields + 1).W)
}

/**
  * One unsigned fixed-width field in implicit source order.
  *
  * The field has no compressor-specific meaning. Frame markers identify the
  * first and final configured fields; callers define the field semantics.
  */
final class MsbFixedFieldBeat(val fieldWidth: Int) extends Bundle {
  require(Set(1, 2, 4, 8).contains(fieldWidth),
    "MSB fixed-field width must be one of 1, 2, 4, or 8 bits")

  val value = UInt(fieldWidth.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}
