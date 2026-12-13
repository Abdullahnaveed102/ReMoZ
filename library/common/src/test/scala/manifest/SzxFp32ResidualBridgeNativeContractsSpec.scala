/*
 * ReMoZ | manifest | SzxFp32ResidualBridgeNativeContractsSpec
 *
 * - Publish an exact format-scoped boundary.
 * - Connect the encoder and decoder through fully native edges.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Contract and native direct-edge checks for the SZx residual bridge. */
class SzxFp32ResidualBridgeNativeContractsSpec extends AnyFlatSpec {
  behavior of "native SZx FP32 residual bridge contract"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail("missing " + name))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail("missing " + name))

  it should "publish an exact format-scoped boundary" in {
    val contract = SzxFp32FormatAdapterContracts.fragment(128)
    assert(contract.category == ModuleCategory.InterfaceAdapter)
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.FullyStallable)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.reuseScope == ReuseScope.FormatBoundary("szx"))
    assert(input(contract, "in").payload ==
      SzxFp32ResidualEncoderContracts.resultPayload(128))
    assert(output(contract, "out").payload ==
      SzxFp32ResidualDecoderContracts.fragmentPayload(128))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "connect the encoder and decoder through fully native edges" in {
    val graph = SzxFp32FormatAdapterInstanceGraphs
      .residualRoundTrip(128)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 3)
    assert(graph.edgeCount == 2)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      (edge.producer.instanceKey, edge.outputName,
        edge.consumer.instanceKey, edge.inputName)) == Vector(
      ("encoder", "out", "fragment-adapter", "in"),
      ("fragment-adapter", "out", "decoder", "in")
    ))
  }

  it should "reject unsupported capacities" in {
    Vector(0, 4097).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        SzxFp32FormatAdapterContracts.fragment(capacity)
      }
      assertThrows[IllegalArgumentException] {
        SzxFp32FormatAdapterInstanceGraphs.residualRoundTrip(capacity)
      }
    }
  }
}
