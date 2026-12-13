/*
 * ReMoZ | api | BaselineScalarProfilesSpec
 *
 * - Freeze exactly four integer profiles and IEEE binary32.
 * - Keep the opaque byte substrate outside the numeric targets.
 */

package modularhwcomp.api

import org.scalatest.flatspec.AnyFlatSpec

class BaselineScalarProfilesSpec extends AnyFlatSpec {
  behavior of "the locked baseline scalar profiles"

  it should "freeze exactly four integer profiles and IEEE binary32" in {
    assert(
      BaselineScalarProfiles.targetNumeric == Vector(
        ScalarFormat.UInt(16),
        ScalarFormat.SInt(16),
        ScalarFormat.UInt(32),
        ScalarFormat.SInt(32),
        ScalarFormat.binary32
      )
    )
    assert(
      BaselineScalarProfiles.targetNumericIds == Vector(
        "uint16",
        "sint16",
        "uint32",
        "sint32",
        "ieee_binary32"
      )
    )
    assert(BaselineScalarProfiles.targetNumeric.forall(_.isNumeric))
    assert(BaselineScalarProfiles.targetNumeric.distinct.size == 5)
  }

  it should "keep the opaque byte substrate outside the numeric targets" in {
    assert(
      BaselineScalarProfiles.transportSubstrates ==
        Vector(ScalarFormatId.opaqueByte8)
    )
    assert(
      BaselineScalarProfiles.transportSubstrateIds == Vector("opaque_byte8")
    )
    assert(!ScalarFormatId.opaqueByte8.isNumeric)
    assert(
      BaselineScalarProfiles.targetNumeric
        .intersect(BaselineScalarProfiles.transportSubstrates)
        .isEmpty
    )
  }

  it should "round-trip every locked external ID through ScalarFormatId" in {
    val formats =
      BaselineScalarProfiles.targetNumeric ++
        BaselineScalarProfiles.transportSubstrates
    val ids =
      BaselineScalarProfiles.targetNumericIds ++
        BaselineScalarProfiles.transportSubstrateIds

    assert(ids.map(ScalarFormatId.parse) == formats.map(Right(_)))
    assert(formats.map(ScalarFormatId.render) == ids.map(Right(_)))
  }

  it should "treat membership as policy without weakening direct compatibility" in {
    val formats = BaselineScalarProfiles.targetNumeric
    formats.foreach { source =>
      formats.foreach { sink =>
        assert(
          ScalarCompatibility.compare(source, sink).directlyConnectable ==
            (source == sink)
        )
      }
    }
    assert(!BaselineScalarProfiles.isTargetNumeric(ScalarFormat.binary16))
    assert(
      BaselineScalarProfiles.isTransportSubstrate(ScalarFormatId.opaqueByte8)
    )
  }
}
