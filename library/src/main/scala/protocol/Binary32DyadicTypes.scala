/*
 * ReMoZ | protocol | Binary32DyadicTypes
 *
 * Fixed physical widths for the canonical exact binary32 dyadic boundary.
 * - Definitions: Binary32DyadicConstants, Binary32CanonicalDyadicBeat.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Fixed physical widths for the canonical exact binary32 dyadic boundary. */
object Binary32DyadicConstants {
  val StoredBits = 32
  val CoefficientBits = 25
  val ExponentBits = 9
}

/**
  * Lane-preserving framed exact-dyadic representation of a binary32 domain
  * split.
  *
  * A clear bypass bit selects one canonical finite-normal value
  * `coefficient * 2^binaryExponent`.  Its coefficient is nonzero and odd.
  * A set bypass bit selects the original non-finite-normal stored pattern in
  * `bypassBits`; coefficient and exponent are then canonical zero.  Inactive
  * lanes are canonical zero in every field and have a clear bypass bit.
  *
  * This record contains no block scale.  A later checked block scaler may add
  * one as frame/block metadata without changing this exact representation.
  */
final class Binary32CanonicalDyadicBeat(val lanes: Int) extends Bundle {
  require(lanes >= 1, "binary32 canonical-dyadic lanes must be positive")

  val coefficient =
    Vec(lanes, SInt(Binary32DyadicConstants.CoefficientBits.W))
  val binaryExponent =
    Vec(lanes, SInt(Binary32DyadicConstants.ExponentBits.W))
  val bypassBits = Vec(lanes, UInt(Binary32DyadicConstants.StoredBits.W))
  val bypassMask = UInt(lanes.W)
  val nSamples = UInt(log2Ceil(lanes + 1).W)
  val frameStart = Bool()
  val frameEnd = Bool()
}
