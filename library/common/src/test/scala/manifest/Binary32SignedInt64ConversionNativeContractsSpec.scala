/*
 * ReMoZ | manifest | Binary32SignedInt64ConversionNativeContractsSpec
 *
 * - Publish the checked nearest-away binary32 conversion.
 * - Publish the signed-int64 nearest-even binary32 conversion.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the generic MGARD-required conversion semantics. */
class Binary32SignedInt64ConversionNativeContractsSpec extends AnyFlatSpec {
  behavior of "binary32 and signed-int64 conversion contracts"

  it should "publish the checked nearest-away binary32 conversion" in {
    val contract = Binary32SignedInt64ConversionContracts.toSigned
    assert(contract.category == ModuleCategory.InterfaceAdapter)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.numericOperationPolicy.get.rounding ==
      RoundingMode.NearestTiesAway)
    assert(contract.numericOperationPolicy.get.intermediateFormat ==
      ScalarFormat.binary32)
    assert(contract.numericOperationPolicy.get.overflow == OverflowPolicy.Reject)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "publish the signed-int64 nearest-even binary32 conversion" in {
    val contract = Binary32SignedInt64ConversionContracts.fromSigned
    assert(contract.numericOperationPolicy.get.rounding ==
      RoundingMode.NearestTiesEven)
    assert(contract.numericOperationPolicy.get.intermediateFormat ==
      ScalarFormat.SInt(64))
    assert(contract.numericOperationPolicy.get.overflow ==
      OverflowPolicy.NotApplicable)
    val both = Vector(
      Binary32SignedInt64ConversionContracts.toSigned,
      Binary32SignedInt64ConversionContracts.fromSigned)
    assert(ModuleRegistry.build(both.map(RegistryEntry(_))).isRight)
  }
}
