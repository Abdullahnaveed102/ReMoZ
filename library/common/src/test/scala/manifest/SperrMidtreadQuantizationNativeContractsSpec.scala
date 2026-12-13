/*
 * ReMoZ | manifest | SperrMidtreadQuantizationNativeContractsSpec
 *
 * - Publish a strict reciprocal family boundary.
 * - Form one direct native quantizer-to-inverse graph.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class SperrMidtreadQuantizationNativeContractsSpec extends AnyFlatSpec {
  behavior of "SPERR mid-tread quantization native contracts"

  it should "publish a strict reciprocal family boundary" in {
    val contracts = Vector(
      SperrMidtreadQuantizationContracts.quantizer,
      SperrMidtreadQuantizationContracts.dequantizer)
    contracts.foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.QuantizationTransform)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.FamilyCore("sperr"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }

  it should "form one direct native quantizer-to-inverse graph" in {
    val graph = SperrMidtreadQuantizationContracts.roundTrip.fold(
      issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }
}
