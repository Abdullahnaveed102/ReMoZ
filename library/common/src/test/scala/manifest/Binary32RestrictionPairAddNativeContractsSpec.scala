/*
 * ReMoZ | manifest | Binary32RestrictionPairAddNativeContractsSpec
 *
 * - Publish one strict generic prediction primitive.
 * - Publish all six input domains and the non-FMA operation order.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the reusable restriction kernel's native contract. */
class Binary32RestrictionPairAddNativeContractsSpec extends AnyFlatSpec {
  behavior of "binary32 restriction pair contract"

  it should "publish one strict generic prediction primitive" in {
    val contract = Binary32RestrictionPairAddContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "publish all six input domains and the non-FMA operation order" in {
    val contract = Binary32RestrictionPairAddContracts.service
    assert(contract.numericOperationPolicy.get.inputDomains.size == 6)
    assert(contract.ports.last.description.contains("no FMA contraction"))
    assert(contract.elaborationParameters.exists(_.name == "operation-order"))
  }
}
