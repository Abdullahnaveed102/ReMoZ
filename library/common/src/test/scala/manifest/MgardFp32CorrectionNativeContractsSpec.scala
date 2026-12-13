/*
 * ReMoZ | manifest | MgardFp32CorrectionNativeContractsSpec
 *
 * - Publish both family children and an exact frame transform.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the public composition boundary for MGARD correction. */
class MgardFp32CorrectionNativeContractsSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 correction contract"

  it should "publish both family children and an exact frame transform" in {
    val contract = MgardFp32CorrectionContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("mgard"))
    val bindings = contract.elaborationParameters.map(x => x.name -> x.value).toMap
    assert(bindings("first-stage") ==
      MgardFp32MassRestrictionContracts.identity.value)
    assert(bindings("second-stage") == MgardFp32MassInverseContracts.identity.value)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }
}
