/*
 * ReMoZ | protocol | Sz3DenseSideStorageTypes
 *
 * SZ3 view of generic dense/side storage metadata.
 * - Definitions: Sz3DenseSideFrameMetadata.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * SZ3 view of generic dense/side storage metadata.
  *
  * The traversal configuration is sufficient to restart the inverse path. The
  * unpredictable count remains explicit for a later byte-format header and for
  * validating that the sparse section has the expected cardinality.
  */
class Sz3DenseSideFrameMetadata(val maxSamples: Int) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val codecConfig       = new Sz3TraversalCodecConfig(maxSamples)
  val unpredictableCount = UInt(log2Ceil(maxSamples + 1).W)
}
