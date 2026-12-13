/*
 * ReMoZ | protocol | Sz3TraversalCodecTypes
 *
 * Frame-scoped command for the first complete bounded SZ3 traversal path.
 * - Definitions: Sz3Binary32TraversalCodecConfig, Sz3TraversalCodecConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Frame-scoped command for the first complete bounded SZ3 traversal path.
  *
  * The command deliberately contains only properties required by the reusable
  * sample-level graph. Byte-format concerns such as section lengths and header
  * versions remain outside this boundary.
  */
/** Typed frame command for the genuine IEEE-binary32 SZ3 traversal profile. */
class Sz3Binary32TraversalCodecConfig(val maxSamples: Int) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val frameId = UInt(16.W)
  val sampleCount = UInt(log2Ceil(maxSamples + 1).W)
  val errorBoundBits = UInt(32.W)
}

class Sz3TraversalCodecConfig(val maxSamples: Int) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val frameId       = UInt(16.W)
  val sampleCount   = UInt(log2Ceil(maxSamples + 1).W)
  val absErrorBound = UInt(32.W)
}
