/*
 * ReMoZ | protocol | FloatingBlockStatisticsTypes
 *
 * Compact tagged floating minimum/maximum result.
 * - Definitions: FloatingMinMaxSummary.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * Compact tagged floating minimum/maximum result.
  *
  * The associated sample block remains in its owner store; this record carries
  * only the identity needed to join later family-specific statistics with that
  * artifact. minBits and maxBits retain their source floating representation.
  */
class FloatingMinMaxSummary(val sampleBits: Int) extends Bundle {
  require(sampleBits >= 1)

  val tag = new BlockTag
  val minBits = UInt(sampleBits.W)
  val maxBits = UInt(sampleBits.W)
}
