/*
 * ReMoZ | manifest | HpezFp32EntropyPayloadBuilder16x16NativeContractsSpec
 *
 * - Publish reciprocal exact-length byte sections.
 * - Publish three native children and three direct storage edges.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Contract and composition proof for the connected HPEZ forward payload. */
class HpezFp32EntropyPayloadBuilder16x16NativeContractsSpec
    extends AnyFlatSpec {
  behavior of "HPEZ Q2 connected forward payload contract"

  it should "publish reciprocal exact-length byte sections" in {
    val forward = HpezFp32EntropyPayloadBuilder16x16Contracts.service
    val inverse = HpezFp32EntropyPayloadByteDecoder16x16Contracts.service
    assert(forward.ports.map(_.name) == Vector(
      "config", "in", "descriptor", "tree_bytes", "entropy_bytes",
      "unpredictable_bytes", "error", "busy"))
    assert(forward.outputs.filter(_.semantics.role == PortRole.Data)
      .map(_.name) == Vector(
        "tree_bytes", "entropy_bytes", "unpredictable_bytes"))
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(forward.category == ModuleCategory.FormatEncapsulation)
    assert(forward.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(forward.correctness ==
      HpezFp32QuantizedArtifactStore16x16Contracts.service.correctness)
    assert(CategoryContractPolicy.validate(forward).isEmpty,
      CategoryContractPolicy.validate(forward).mkString("; "))
  }

  it should "publish three native children and three direct storage edges" in {
    val graph = HpezFp32EntropyPayloadBuilder16x16InstanceGraphs
      .implementation.fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 3)
    assert(graph.edgeCount == 3)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).sorted == Vector(
      "entropy-byte-scheduler", "quantized-artifact-store",
      "raw-side-serializer"))
  }
}
