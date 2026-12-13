/*
 * ReMoZ | protocol | SzxFp32ResidualDecodeTypes
 *
 * Parsed nonconstant SZx residual bytes for one sample.
 * - Definitions: SzxFp32ResidualFragment, SzxFp32ReconstructedSample.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Parsed nonconstant SZx residual bytes for one sample.
  *
  * residualBytes packs transmitted stream bytes into successive low-order byte
  * lanes. Every byte lane at or above transmittedBytes is canonical zero.
  */
class SzxFp32ResidualFragment(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096)

  val tag = new BlockTag
  val position = UInt(math.max(1, log2Ceil(maxBlockSize)).W)
  val requiredBytes = UInt(3.W)
  val leadingBytes = UInt(2.W)
  val transmittedBytes = UInt(3.W)
  val residualBytes = UInt(32.W)
}

/** One reconstructed sample and explicit arithmetic/parser status. */
class SzxFp32ReconstructedSample(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096)

  val tag = new BlockTag
  val position = UInt(math.max(1, log2Ceil(maxBlockSize)).W)
  val storedBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
}
