/*
 * ReMoZ | manifest | DenseSideAddressedSymbolReplayNativeContractsSpec
 *
 * - Publish a strict exact generic UInt16 replay boundary.
 * - Connect directly to a UInt16 plus FP32 addressed store.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Contract and direct-graph coverage for generic addressed symbol replay. */
class DenseSideAddressedSymbolReplayNativeContractsSpec extends AnyFlatSpec {
  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity)

  behavior of "DenseSideAddressedSymbolReplay native contract"

  it should "publish a strict exact generic UInt16 replay boundary" in {
    val contract = DenseSideAddressedSymbolReplayContracts.replay(
      symbolBits = 16,
      sideBits = 32,
      maxFrameItems = 256,
      maxSideItems = 256,
      frameIdBits = 16,
      metadataBits = 256,
      sideSentinel = Some(0))
    assert(contract.identity == DenseSideAddressedSymbolReplayContracts.identity)
    assert(contract.category == ModuleCategory.InterfaceAdapter)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.ports.map(_.name) == Vector(
      "descriptor", "dense_in", "dense_read", "out", "error", "busy"))
    val bindings = contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap
    assert(bindings("symbol-bits") == "16")
    assert(bindings("side-sentinel") == "0")
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "connect directly to a UInt16 plus FP32 addressed store" in {
    val graph = requireGraph(
      DenseSideAddressedSymbolReplayInstanceGraphs.checkedStoreReplay(
        symbolBits = 16,
        sideBits = 32,
        maxFrameItems = 256,
        maxSideItems = 256,
        frameIdBits = 16,
        metadataBits = 256,
        sideSentinel = Some(0),
        useExplicitBlockRam = true))
    assert(graph.identity ==
      DenseSideAddressedSymbolReplayInstanceGraphs.checkedStoreReplayIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 3)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").sorted == Vector(
      "addressed-store.dense_out->symbol-replay.dense_in",
      "addressed-store.descriptor->symbol-replay.descriptor",
      "symbol-replay.dense_read->addressed-store.dense_read"))
  }

  it should "separate sentinel-constrained and unconstrained contracts" in {
    val checked = DenseSideAddressedSymbolReplayContracts.replay(
      16, 32, 256, 256, 16, 256, Some(0))
    val unconstrained = DenseSideAddressedSymbolReplayContracts.replay(
      16, 32, 256, 256, 16, 256, None)
    assert(checked != unconstrained)
    assert(checked.elaborationParameters != unconstrained.elaborationParameters)
  }
}
