/*
 * ReMoZ | protocol | FloatingDomainTypes
 *
 * Separate normal floating-point inputs from exceptional bit patterns.
 * - Each active lane carries either a normal value or the original stored bits.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil
import modularhwcomp.api.ScalarFormat

/**
  * Exact framed partition between finite-normal floating patterns and the
  * exceptional stored-pattern side bypass.
  *
  * Active samples occupy the contiguous low-index prefix selected by
  * `nSamples`. For each active lane exactly one payload is meaningful:
  * `finiteNormalBits` when `bypassMask` is clear, or `bypassBits` when it is
  * set. The other payload is canonical zero. Inactive lanes are canonical zero
  * in both vectors and have a clear mask bit.
  *
  * This is a representation record. It does not perform floating arithmetic
  * and it preserves the original lane position of every bypassed pattern.
  */
final class FloatingDomainSplitBeat(
    val scalarFormat: ScalarFormat,
    val lanes: Int
) extends Bundle {
  require(
    scalarFormat == ScalarFormat.binary16 ||
      scalarFormat == ScalarFormat.BFloat16 ||
      scalarFormat == ScalarFormat.binary32,
    "FloatingDomainSplitBeat supports only ieee-binary16, bfloat16, or ieee-binary32"
  )
  require(lanes >= 1, "FloatingDomainSplitBeat lanes must be positive")

  val finiteNormalBits = Vec(lanes, UInt(scalarFormat.storageBits.W))
  val bypassBits = Vec(lanes, UInt(scalarFormat.storageBits.W))
  val bypassMask = UInt(lanes.W)
  val nSamples = UInt(log2Ceil(lanes + 1).W)
  val frameStart = Bool()
  val frameEnd = Bool()
}
