/*
 * ReMoZ | manifest | SperrCdf97NativeContractsSpec
 *
 * - Publish four strict reciprocal binary64 frame transforms.
 * - Bind finite lane-one samples and separately rounded output.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks all vector/tile CDF9/7 public boundaries and reciprocal graphs. */
class SperrCdf97NativeContractsSpec extends AnyFlatSpec {
  behavior of "SPERR CDF9/7 native contracts"

  it should "publish four strict reciprocal binary64 frame transforms" in {
    val contracts = Vector(
      SperrCdf97Contracts.forward16,
      SperrCdf97Contracts.inverse16,
      SperrCdf97Contracts.forward2D,
      SperrCdf97Contracts.inverse2D)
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

  it should "bind finite lane-one samples and separately rounded output" in {
    val policy = SperrCdf97Contracts.forward16.numericOperationPolicy.get
    assert(SperrCdf97Contracts.samples.format == ScalarFormat.binary64)
    assert(SperrCdf97Contracts.samples.lanes == 1)
    assert(policy.inputDomains == Vector(ScopedNumericInputDomain(
      NumericFieldReference("in", "samples"), NumericInputDomain.Finite)))
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "samples")))
  }

  it should "form direct native vector and tile reciprocal graphs" in {
    val graphs = Vector(
      SperrCdf97Contracts.roundTrip16,
      SperrCdf97Contracts.roundTrip2D)
    graphs.foreach { result =>
      val graph = result.fold(issues => fail(issues.mkString("; ")), identity)
      assert(graph.nodeCount == 2)
      assert(graph.edgeCount == 1)
      assert(graph.isFullyNative)
    }
  }
}
