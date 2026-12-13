/*
 * ReMoZ | manifest | MgardFp32DecomposeLevelNativeContractsSpec
 *
 * - Publish a reciprocal exact transform and its child boundaries.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the exact family/reusable composition boundary for decomposition. */
class MgardFp32DecomposeLevelNativeContractsSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 decompose-level contract"

  it should "publish a reciprocal exact transform and its child boundaries" in {
    val contract = MgardFp32DecomposeLevelContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("mgard"))
    assert(contract.inverse.exists(_.value.endsWith("recompose-level64")))
    val bindings = contract.elaborationParameters.map(x => x.name -> x.value).toMap
    assert(bindings("prolongation") == MgardFp32ProlongationContracts.identity.value)
    assert(bindings("correction") == MgardFp32CorrectionContracts.identity.value)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }
}
