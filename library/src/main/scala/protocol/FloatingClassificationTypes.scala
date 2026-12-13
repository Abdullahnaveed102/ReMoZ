/*
 * ReMoZ | protocol | FloatingClassificationTypes
 *
 * Exact classification of one selected floating stored-bit representation.
 * - Definitions: FloatingClassificationRecord.
 */

package modularhwcomp.protocol

import chisel3._
import modularhwcomp.api.ScalarFormat

/**
  * Exact classification of one selected floating stored-bit representation.
  *
  * The storedBits field is retained verbatim. Exactly one of the six class
  * flags is asserted for every pattern. The sign field is independent of the
  * class and remains meaningful for zeros, infinities, and NaNs as a
  * representation bit.
  */
final class FloatingClassificationRecord(
    val scalarFormat: ScalarFormat
) extends Bundle {
  require(
    scalarFormat != null,
    "FloatingClassificationRecord scalarFormat cannot be null"
  )
  require(
    scalarFormat == ScalarFormat.binary16 ||
      scalarFormat == ScalarFormat.BFloat16 ||
      scalarFormat == ScalarFormat.binary32,
    "FloatingClassificationRecord supports only ieee-binary16, bfloat16, or ieee-binary32"
  )

  val storedBits = UInt(scalarFormat.storageBits.W)
  val sign = Bool()
  val isZero = Bool()
  val isSubnormal = Bool()
  val isNormal = Bool()
  val isInfinity = Bool()
  val isQuietNaN = Bool()
  val isSignalingNaN = Bool()
}
