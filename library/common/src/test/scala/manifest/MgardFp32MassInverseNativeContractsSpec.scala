/*
 * ReMoZ | manifest | MgardFp32MassInverseNativeContractsSpec
 *
 * - Publish a strict family transform with explicit generic solver.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the MGARD coefficient wrapper around the reusable Thomas solver. */
class MgardFp32MassInverseNativeContractsSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 mass inverse contract"

  it should "publish a strict family transform with explicit generic solver" in {
    val contract = MgardFp32MassInverseContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("mgard"))
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.elaborationParameters.exists(
      binding => binding.name == "solver" &&
        binding.value == "generic-binary32-thomas"))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }
}
