/*
 * ReMoZ | manifest | SzxFp32FormatAdapterNativeContractsSpec
 *
 * - Publish exact format-scoped state and leading adapters.
 * - Build fully native state and leading packing paths.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Strict publication-contract checks for explicit SZx format adapters. */
class SzxFp32FormatAdapterNativeContractsSpec extends AnyFlatSpec {
  behavior of "native SZx FP32 format-adapter contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail("missing " + name))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail("missing " + name))

  it should "publish exact format-scoped state and leading adapters" in {
    val state = SzxFp32FormatAdapterContracts.state(128)
    val leading = SzxFp32FormatAdapterContracts.leading(128)
    Vector(state, leading).foreach { contract =>
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.stateScope == StateScope.Beat)
      assert(contract.stallBehavior == StallBehavior.FullyStallable)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.FormatBoundary("szx"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }

    assert(input(state, "in").payload ==
      SzxFp32PrecisionSelectorContracts.resultPayload(128))
    assert(output(state, "out").payload ==
      MsbFixedFieldContracts.field(1))
    assert(input(leading, "in").payload ==
      SzxFp32ResidualEncoderContracts.resultPayload(128))
    assert(output(leading, "out").payload ==
      MsbFixedFieldContracts.field(2))
  }

  it should "build fully native state and leading packing paths" in {
    val state = SzxFp32FormatAdapterInstanceGraphs
      .statePath(128, 32)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(state.nodeCount == 3)
    assert(state.edgeCount == 2)
    assert(state.isFullyNative)
    assert(state.edges.map(edge =>
      (edge.producer.instanceKey, edge.outputName,
        edge.consumer.instanceKey, edge.inputName)) == Vector(
      ("precision", "out", "state-adapter", "in"),
      ("state-adapter", "out", "state-packer", "in")
    ))

    val leading = SzxFp32FormatAdapterInstanceGraphs
      .leadingPath(128)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(leading.nodeCount == 3)
    assert(leading.edgeCount == 2)
    assert(leading.isFullyNative)
    assert(leading.edges.map(edge =>
      (edge.producer.instanceKey, edge.outputName,
        edge.consumer.instanceKey, edge.inputName)) == Vector(
      ("residual", "out", "leading-adapter", "in"),
      ("leading-adapter", "out", "leading-packer", "in")
    ))
  }

  it should "reject unsupported public capacities" in {
    Vector(0, 4097).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        SzxFp32FormatAdapterContracts.state(capacity)
      }
      assertThrows[IllegalArgumentException] {
        SzxFp32FormatAdapterContracts.leading(capacity)
      }
      assertThrows[IllegalArgumentException] {
        SzxFp32FormatAdapterInstanceGraphs.leadingPath(capacity)
      }
    }
    assertThrows[IllegalArgumentException] {
      SzxFp32FormatAdapterInstanceGraphs.statePath(128, 0)
    }
  }
}
