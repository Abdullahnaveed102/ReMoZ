/*
 * ReMoZ | protocol | SzxFp32Types
 *
 * Genuine SZx FP32 block statistics after the reusable finite min/max scan.
 * - Definitions: SzxFp32BlockStatistics.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * Genuine SZx FP32 block statistics after the reusable finite min/max scan.
  *
  * All numeric fields are raw IEEE-binary32 stored words. On success, samples,
  * tag, min, max, radius, and median are meaningful. A failed record is fully
  * canonical zero except isValid=false and its non-Success status.
  */
class SzxFp32BlockStatistics(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1)

  val tag = new BlockTag
  val samples = Vec(maxBlockSize, UInt(32.W))
  val minBits = UInt(32.W)
  val maxBits = UInt(32.W)
  val radiusBits = UInt(32.W)
  val medianBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
}
