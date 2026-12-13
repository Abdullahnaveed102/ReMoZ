/*
 * ReMoZ | manifest | HpezFp32EntropyPayloadDecoder16x16NativeContractsSpec
 *
 * - Match all physical command fields and the format boundary.
 * - Publish native addressed-store replay and reconstruction edges.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.families.hpez.HpezFp32EntropyPayloadDecodeConfig16x16
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the connected compact-payload inverse and its only direct edge. */
class HpezFp32EntropyPayloadDecoder16x16NativeContractsSpec
    extends AnyFlatSpec {
  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph =
    result.fold(issues => fail(issues.mkString(", ")), identity)

  behavior of "HPEZ Q2 connected entropy-payload inverse contract"

  it should "match all physical command fields and the format boundary" in {
    val config = new HpezFp32EntropyPayloadDecodeConfig16x16
    assert(config.elements.keySet == Set(
      "frameId", "leafCount", "treeByteCount", "entropyBitCount",
      "entropyByteCount", "levelErrorBoundBits", "unpredictableCount"))
    val contract = HpezFp32EntropyPayloadDecoder16x16Contracts.service
    assert(contract.ports.map(_.name) == Vector(
      "config", "tree_bytes", "entropy_bytes", "unpredictable", "out",
      "error", "busy"))
    assert(contract.category == ModuleCategory.FormatEncapsulation)
    assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.inverse.isEmpty)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "publish native addressed-store replay and reconstruction edges" in {
    val graph = requireGraph(
      HpezFp32EntropyPayloadDecoder16x16InstanceGraphs.implementation)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 4)
    assert(graph.isFullyNative)
    assert(graph.edges.exists(edge =>
      edge.producer.instanceKey == "dense-side-frame-store" &&
        edge.outputName == "descriptor" &&
        edge.consumer.instanceKey == "addressed-symbol-replay"))
    assert(graph.edges.exists(edge =>
      edge.producer.instanceKey == "addressed-symbol-replay" &&
        edge.outputName == "out" &&
        edge.consumer.instanceKey == "predictive-reconstruction" &&
        edge.inputName == "indices"))
  }
}
