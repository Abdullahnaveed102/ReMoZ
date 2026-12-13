/*
 * ReMoZ | manifest | MgardFp32RecomposeLevelNativeContractsSpec
 *
 * - Reciprocally name decomposition and retain exact child stages.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the reciprocal public boundary for MGARD recomposition. */
class MgardFp32RecomposeLevelNativeContractsSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 recompose-level contract"

  it should "reciprocally name decomposition and retain exact child stages" in {
    val contract = MgardFp32RecomposeLevelContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("mgard"))
    assert(contract.inverse.contains(MgardFp32DecomposeLevelContracts.identity))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }
}
