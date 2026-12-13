/*
 * ReMoZ | manifest | SzxFp32BlockedStreamNativeContractsSpec
 *
 * - Publish exact family artifacts and an identified upstream format.
 * - Publish a strict reciprocal parser and direct byte edge.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Publication-contract checks for the upstream SZx blocked-stream pair. */
class SzxFp32BlockedStreamNativeContractsSpec extends AnyFlatSpec {
  behavior of "native SZx FP32 blocked-stream contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail("missing " + name))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail("missing " + name))

  it should "publish exact family artifacts and an identified upstream format" in {
    val contract = SzxFp32BlockedStreamContracts.serializer(4096)
    assert(contract.category == ModuleCategory.FormatEncapsulation)
    assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.reuseScope == ReuseScope.FormatBoundary("szx"))
    assert(contract.inverse.contains(
      SzxFp32BlockedStreamContracts.parserIdentity))
    assert(input(contract, "block").payload ==
      SzxFp32PrecisionSelectorContracts.resultPayload(128))
    assert(input(contract, "residual").payload ==
      SzxFp32ResidualDecoderContracts.fragmentPayload(128))
    assert(output(contract, "out").payload ==
      SzxFp32BlockedStreamContracts.bytes)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "publish a strict reciprocal parser and direct byte edge" in {
    val contract = SzxFp32BlockedStreamContracts.parser(4096)
    assert(contract.category == ModuleCategory.FormatEncapsulation)
    assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.reuseScope == ReuseScope.FormatBoundary("szx"))
    assert(contract.inverse.contains(
      SzxFp32BlockedStreamContracts.serializerIdentity))
    assert(input(contract, "in").payload ==
      SzxFp32BlockedStreamContracts.bytes)
    assert(output(contract, "block").payload ==
      SzxFp32PrecisionSelectorContracts.resultPayload(128))
    assert(output(contract, "residual").payload ==
      SzxFp32ResidualDecoderContracts.fragmentPayload(128))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))

    val graph = SzxFp32BlockedStreamInstanceGraphs.roundTrip(4096)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.edges.size == 1)
    assert(graph.nodeCount == 2)
  }

  it should "reject unsupported public frame capacities" in {
    Vector(0, 127, 129, 4097).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        SzxFp32BlockedStreamContracts.serializer(capacity)
      }
      assertThrows[IllegalArgumentException] {
        SzxFp32BlockedStreamContracts.parser(capacity)
      }
    }
  }
}
