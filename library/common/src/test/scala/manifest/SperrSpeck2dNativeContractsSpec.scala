/*
 * ReMoZ | manifest | SperrSpeck2dNativeContractsSpec
 *
 * - Publish a strict reciprocal family boundary.
 * - Form one directly compatible exact stream round trip.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class SperrSpeck2dNativeContractsSpec extends AnyFlatSpec {
  behavior of "SPERR SPECK2D native contracts"

  it should "publish a strict reciprocal family boundary" in {
    val contracts = Vector(
      SperrSpeck2dContracts.encoder,
      SperrSpeck2dContracts.decoder)
    contracts.foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.FamilyCore("sperr"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }

  it should "form one directly compatible exact stream round trip" in {
    val graph = SperrSpeck2dContracts.roundTrip.fold(
      issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }
}
