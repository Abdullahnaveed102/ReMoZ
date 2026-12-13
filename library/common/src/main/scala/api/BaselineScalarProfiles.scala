/*
 * ReMoZ | api | BaselineScalarProfiles
 *
 * Locked scalar targets for the project's complete-codec qualification work.
 * - Methods: isTargetNumeric, isTransportSubstrate.
 */

package modularhwcomp.api

/**
  * Locked scalar targets for the project's complete-codec qualification work.
  *
  * Membership here is a roadmap policy, not evidence that every codec already
  * implements or physically qualifies a profile.  Actual support remains in
  * the independently validated datatype-support matrix.  Opaque bytes are
  * listed separately because they are the common encoded-stream substrate and
  * do not carry numeric meaning.
  */
object BaselineScalarProfiles {
  val targetNumeric: Vector[ScalarFormat] = Vector(
    ScalarFormat.UInt(16),
    ScalarFormat.SInt(16),
    ScalarFormat.UInt(32),
    ScalarFormat.SInt(32),
    ScalarFormat.binary32
  )

  val transportSubstrates: Vector[ScalarFormat.Opaque] =
    Vector(ScalarFormatId.opaqueByte8)

  val targetNumericIds: Vector[String] = Vector(
    "uint16",
    "sint16",
    "uint32",
    "sint32",
    "ieee_binary32"
  )

  val transportSubstrateIds: Vector[String] = Vector("opaque_byte8")

  def isTargetNumeric(format: ScalarFormat): Boolean =
    targetNumeric.contains(format)

  def isTransportSubstrate(format: ScalarFormat): Boolean =
    transportSubstrates.contains(format)
}
