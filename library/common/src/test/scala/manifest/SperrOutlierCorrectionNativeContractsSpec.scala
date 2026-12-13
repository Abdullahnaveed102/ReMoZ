/*
 * ReMoZ | manifest | SperrOutlierCorrectionNativeContractsSpec
 *
 * - Publish strict exact family boundaries.
 * - State the upstream binary64 rounding and rejection policy.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class SperrOutlierCorrectionNativeContractsSpec extends AnyFlatSpec {
  behavior of "SPERR outlier correction native contracts"

  it should "publish strict exact family boundaries" in {
    val contracts = Vector(
      SperrOutlierCorrectionContracts.quantizer,
      SperrOutlierCorrectionContracts.corrector)
    contracts.foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.QuantizationTransform)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.FamilyCore("sperr"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }

  it should "state the upstream binary64 rounding and rejection policy" in {
    Vector(
      SperrOutlierCorrectionContracts.quantizer,
      SperrOutlierCorrectionContracts.corrector).foreach { contract =>
      val policy = contract.numericOperationPolicy.get
      assert(policy.rounding == RoundingMode.NearestTiesEven)
      assert(policy.nan == NaNPolicy.Reject)
      assert(policy.infinity == InfinityPolicy.Reject)
      assert(policy.intermediateFormat == modularhwcomp.api.ScalarFormat.binary64)
    }
    assert(SperrOutlierCorrectionContracts.quantizer.numericOperationPolicy.get.comparison ==
      ComparisonPolicy.NotApplicable)
    assert(SperrOutlierCorrectionContracts.corrector.numericOperationPolicy.get.comparison ==
      ComparisonPolicy.NotApplicable)
  }
}
