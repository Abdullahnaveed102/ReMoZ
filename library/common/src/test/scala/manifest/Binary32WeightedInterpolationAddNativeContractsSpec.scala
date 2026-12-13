/*
 * ReMoZ | manifest | Binary32WeightedInterpolationAddNativeContractsSpec
 *
 * - Publish one strict generic prediction primitive.
 * - Make the operation order and every numeric domain explicit.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the generic interpolation kernel's native contract. */
class Binary32WeightedInterpolationAddNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "binary32 weighted interpolation contract"

  it should "publish one strict generic prediction primitive" in {
    val contract = Binary32WeightedInterpolationAddContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "make the operation order and every numeric domain explicit" in {
    val contract = Binary32WeightedInterpolationAddContracts.service
    assert(contract.ports.last.description.contains("not contracted into an FMA"))
    assert(contract.elaborationParameters.exists(_.name == "operation-order"))
    assert(contract.numericOperationPolicy.get.inputDomains.size == 6)
  }
}
