/*
 * ReMoZ | manifest | MgardFp32ProlongationNativeContractsSpec
 *
 * - Publish one strict family transform around generic arithmetic.
 * - Make level mesh order and numeric semantics explicit.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks MGARD's hierarchy wrapper without misclassifying it as generic. */
class MgardFp32ProlongationNativeContractsSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 per-level prolongation contract"

  it should "publish one strict family transform around generic arithmetic" in {
    val contract = MgardFp32ProlongationContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("mgard"))
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "make level mesh order and numeric semantics explicit" in {
    val contract = MgardFp32ProlongationContracts.service
    assert(contract.elaborationParameters.exists(
      binding => binding.name == "hierarchy-shapes" &&
        binding.value == "2-3-5-9-17-33-64"))
    assert(contract.ports.find(_.name == "cfg").get.description.contains("[1,6]"))
    assert(contract.numericOperationPolicy.get.correctlyRoundedDestination
      .contains(NumericFieldReference("out", "samples")))
  }
}
