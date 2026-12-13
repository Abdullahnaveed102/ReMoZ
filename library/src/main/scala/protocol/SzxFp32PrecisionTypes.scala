/*
 * ReMoZ | protocol | SzxFp32PrecisionTypes
 *
 * Frame-scoped positive finite binary32 absolute error bound for SZx.
 * - Definitions: SzxFp32ErrorBoundConfig, SzxFp32PrecisionSummary.
 */

package modularhwcomp.protocol

import chisel3._

/** Frame-scoped positive finite binary32 absolute error bound for SZx. */
class SzxFp32ErrorBoundConfig extends Bundle {
  val frameId = UInt(16.W)
  val errorBoundBits = UInt(32.W)
}

/**
  * Compact block decision emitted by the genuine SZx precision selector.
  *
  * The original samples remain in the parent artifact store. A constant block
  * uses storedMedianBits directly. A nonconstant block uses requiredBits and
  * storedMedianBits to encode every sample in order.
  */
class SzxFp32PrecisionSummary extends Bundle {
  val tag = new BlockTag
  val constantBlock = Bool()
  val requiredBits = UInt(6.W)
  val storedMedianBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
}
