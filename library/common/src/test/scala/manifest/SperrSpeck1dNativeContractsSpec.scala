/*
 * ReMoZ | manifest | SperrSpeck1dNativeContractsSpec
 *
 * - Publish a strict reciprocal outlier-coding boundary.
 * - Form one directly compatible correction-stream round trip.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class SperrSpeck1dNativeContractsSpec extends AnyFlatSpec {
  behavior of "SPERR SPECK1D native contracts"

  it should "publish a strict reciprocal outlier-coding boundary" in {
    val contracts = Vector(
      SperrSpeck1dContracts.encoder,
      SperrSpeck1dContracts.decoder)
    contracts.foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.FamilyCore("sperr"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }

  it should "form one directly compatible correction-stream round trip" in {
    val graph = SperrSpeck1dContracts.roundTrip.fold(
      issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }
}
