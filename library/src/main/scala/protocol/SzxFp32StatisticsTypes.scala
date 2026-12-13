/*
 * ReMoZ | protocol | SzxFp32StatisticsTypes
 *
 * Compact result of the genuine SZx binary32 range/radius sequence.
 * - Definitions: SzxFp32RadiusSummary, SzxFp32MedianSummary.
 */

package modularhwcomp.protocol

import chisel3._

/** Compact result of the genuine SZx binary32 range/radius sequence. */
class SzxFp32RadiusSummary extends Bundle {
  val tag = new BlockTag
  val minBits = UInt(32.W)
  val maxBits = UInt(32.W)
  val radiusBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
}

/** Compact result of the genuine SZx binary32 median sequence. */
class SzxFp32MedianSummary extends Bundle {
  val tag = new BlockTag
  val minBits = UInt(32.W)
  val maxBits = UInt(32.W)
  val radiusBits = UInt(32.W)
  val medianBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
}
