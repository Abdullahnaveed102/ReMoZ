/*
 * ReMoZ | protocol | SzxFp32ResidualTypes
 *
 * Block-scoped retained-precision configuration for SZx residual encoding.
 * - Definitions: SzxFp32ResidualBlockConfig, SzxFp32ResidualSymbol.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Block-scoped retained-precision configuration for SZx residual encoding. */
class SzxFp32ResidualBlockConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096)

  val tag = new BlockTag
  val requiredBits = UInt(6.W)
  val storedMedianBits = UInt(32.W)
}

/**
  * One upstream SZx truncated-delta symbol before section serialization.
  *
  * truncatedWord is the binary32 delta shifted right by the block's padding
  * count. The serializer emits bytes starting at 4-requiredBytes, omitting the
  * leadingBytes that match the previous symbol.
  */
class SzxFp32ResidualSymbol(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096)

  val tag = new BlockTag
  val position = UInt(math.max(1, log2Ceil(maxBlockSize)).W)
  val requiredBytes = UInt(3.W)
  val leadingBytes = UInt(2.W)
  val transmittedBytes = UInt(3.W)
  val deltaBits = UInt(32.W)
  val truncatedWord = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
}
