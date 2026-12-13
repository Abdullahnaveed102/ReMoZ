/*
 * ReMoZ | manifest | MgardFp32LinfQuantum64NativeContractsSpec
 *
 * - Publish the exact family rule without claiming generic reuse.
 * - Bind correct rounding to the emitted quantum.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the selected MGARD profile rule to one strict native boundary. */
class MgardFp32LinfQuantum64NativeContractsSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 L-infinity quantum contract"

  it should "publish the exact family rule without claiming generic reuse" in {
    val contract = MgardFp32LinfQuantum64Contracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("mgard"))
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.elaborationParameters.exists(
      binding => binding.name == "hierarchy-levels" && binding.value == "7"))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "bind correct rounding to the emitted quantum" in {
    val policy = MgardFp32LinfQuantum64Contracts.service
      .numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "quantum_bits")))
    assert(policy.inputDomains.exists(_.domain ==
      NumericInputDomain.PositiveFiniteNonzero))
  }
}
