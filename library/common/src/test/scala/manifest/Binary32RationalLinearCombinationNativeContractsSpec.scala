/*
 * ReMoZ | manifest | Binary32RationalLinearCombinationNativeContractsSpec
 *
 * - Publish a valid bounded generic prediction primitive.
 * - Make true division active bounds and canonical lanes explicit.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the reusable binary32 rational-combination contract. */
class Binary32RationalLinearCombinationNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "binary32 rational linear-combination native contract"

  it should "publish a valid bounded generic prediction primitive" in {
    val contract = Binary32RationalLinearCombinationContracts.service(6)
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "make true division active bounds and canonical lanes explicit" in {
    val contract = Binary32RationalLinearCombinationContracts.service(6)
    val inputDescription = contract.ports.head.description
    val outputDescription = contract.ports.last.description
    assert(inputDescription.contains("n_terms in [1,6]"))
    assert(inputDescription.contains("finite nonzero denominator"))
    assert(inputDescription.contains("canonical +0"))
    assert(outputDescription.contains("correctly rounded division"))
    assert(outputDescription.contains("no FMA"))
    assert(contract.numericOperationPolicy.get.inputDomains.size == 13)
  }
}
