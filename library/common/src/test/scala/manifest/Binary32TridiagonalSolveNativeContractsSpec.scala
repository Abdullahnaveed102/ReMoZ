/*
 * ReMoZ | manifest | Binary32TridiagonalSolveNativeContractsSpec
 *
 * - Publish one strict generic frame transform.
 * - Bind order capacity indexing and arithmetic policy explicitly.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the bounded Thomas solver's reusable native boundary. */
class Binary32TridiagonalSolveNativeContractsSpec extends AnyFlatSpec {
  behavior of "binary32 tridiagonal solver contract"

  it should "publish one strict generic frame transform" in {
    val contract = Binary32TridiagonalSolveContracts.service(64)
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "bind order capacity indexing and arithmetic policy explicitly" in {
    val contract = Binary32TridiagonalSolveContracts.service(64)
    assert(contract.ports.head.description.contains("[2,64]"))
    assert(contract.elaborationParameters.exists(
      binding => binding.name == "max-order" && binding.value == "64"))
    assert(contract.numericOperationPolicy.get.inputDomains.size == 4)
    assert(contract.numericOperationPolicy.get.correctlyRoundedDestination
      .contains(NumericFieldReference("out", "value_bits")))
  }
}
