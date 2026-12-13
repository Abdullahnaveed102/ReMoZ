/*
 * ReMoZ | manifest | SperrPweCoefficientAnalyzerNativeContractsSpec
 *
 * - Publish its exact bounded analysis and replay semantics.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class SperrPweCoefficientAnalyzerNativeContractsSpec extends AnyFlatSpec {
  behavior of "SPERR PWE coefficient analyzer native contract"

  it should "publish its exact bounded analysis and replay semantics" in {
    val contract = SperrPweCoefficientAnalyzerContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.reuseScope == ReuseScope.FamilyCore("sperr"))
    assert(contract.numericOperationPolicy.nonEmpty)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    assert(ModuleRegistry.build(Vector(RegistryEntry(contract))).isRight)
  }
}
