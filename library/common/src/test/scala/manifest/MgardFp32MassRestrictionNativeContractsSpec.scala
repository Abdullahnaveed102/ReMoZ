/*
 * ReMoZ | manifest | MgardFp32MassRestrictionNativeContractsSpec
 *
 * - Publish exact family scheduling and both generic dependencies.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks MGARD's family schedule around two reusable arithmetic services. */
class MgardFp32MassRestrictionNativeContractsSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 mass/restriction contract"

  it should "publish exact family scheduling and both generic dependencies" in {
    val contract = MgardFp32MassRestrictionContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("mgard"))
    assert(contract.correctness == CorrectnessClass.Exact)
    val bindings = contract.elaborationParameters.map(x => x.name -> x.value).toMap
    assert(bindings("row-primitive") ==
      "generic-binary32-tridiagonal-row-apply")
    assert(bindings("restriction-primitive") ==
      "generic-binary32-restriction-pair-add")
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }
}
