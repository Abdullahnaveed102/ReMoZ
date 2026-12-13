/*
 * ReMoZ | protocol | ZfpFileTypes
 *
 * Constants fixed by the zfp reversible one-dimensional int32 file format.
 * - Definitions: ZfpInt32FileFormat, ZfpInt32DecodedHeader, ZfpInt32FileReadCommand.
 */

package modularhwcomp.protocol

import chisel3._

/** Constants fixed by the zfp reversible one-dimensional int32 file format. */
object ZfpInt32FileFormat {
  val HeaderBits = 96
  val HeaderBytes = 12
  val CodecVersion = 5
  val ReversibleMode = 2176
  val MaxHeaderItems: BigInt = BigInt(1) << 48
  val MaxHardwareItems: BigInt = BigInt(1) << 34
}

/**
  * Validated information recovered from the exact 96-bit zfp file header.
  *
  * The external header has no frame identifier. A commanded reader attaches
  * its local frame ID when configuring later block and embedded-record stages.
  */
class ZfpInt32DecodedHeader extends Bundle {
  val sourceItemCount = UInt(64.W)
}

/** Local command needed before parsing a self-describing zfp byte frame. */
class ZfpInt32FileReadCommand extends Bundle {
  val frameId = UInt(16.W)
}
