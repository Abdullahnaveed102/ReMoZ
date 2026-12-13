/*
 * ReMoZ | manifest | Binary32TridiagonalRowApplyNativeContractsSpec
 *
 * - Publish an exact generic beat-transform service.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the public contract of the reusable tridiagonal row primitive. */
class Binary32TridiagonalRowApplyNativeContractsSpec extends AnyFlatSpec {
  behavior of "binary32 tridiagonal row-apply contract"

  it should "publish an exact generic beat-transform service" in {
    val contract = Binary32TridiagonalRowApplyContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.ports.map(_.name) == Vector("in", "out"))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }
}
