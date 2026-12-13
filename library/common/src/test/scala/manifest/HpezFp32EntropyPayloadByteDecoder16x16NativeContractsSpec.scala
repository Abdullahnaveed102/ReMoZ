/*
 * ReMoZ | manifest | HpezFp32EntropyPayloadByteDecoder16x16NativeContractsSpec
 *
 * - Publish three exact byte sections and a raster FP32 output.
 * - Publish the family inverse and reusable raw-side parser separately.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Contract proof for the all-byte HPEZ project-payload inverse. */
class HpezFp32EntropyPayloadByteDecoder16x16NativeContractsSpec
    extends AnyFlatSpec {
  behavior of "HPEZ Q2 all-byte payload inverse contract"

  it should "publish three exact byte sections and a raster FP32 output" in {
    val contract = HpezFp32EntropyPayloadByteDecoder16x16Contracts.service
    assert(contract.ports.map(_.name) == Vector(
      "config", "tree_bytes", "entropy_bytes", "unpredictable_bytes",
      "out", "error", "busy"))
    val dataInputs = contract.inputs.filter(_.semantics.role == PortRole.Data)
    assert(dataInputs.map(_.name) == Vector(
      "tree_bytes", "entropy_bytes", "unpredictable_bytes"))
    assert(dataInputs.find(_.name == "tree_bytes").get.payload
      .isInstanceOf[PayloadType.Bytes])
    assert(dataInputs.find(_.name == "entropy_bytes").get.payload ==
      HpezFp32EntropyByteScheduler16x16Contracts.decoder.inputs
        .find(_.name == "entropy_bytes").get.payload)
    assert(dataInputs.find(_.name == "unpredictable_bytes").get.payload
      .isInstanceOf[PayloadType.Bytes])
    assert(contract.category == ModuleCategory.FormatEncapsulation)
    assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "publish the family inverse and reusable raw-side parser separately" in {
    val graph = HpezFp32EntropyPayloadByteDecoder16x16InstanceGraphs
      .implementation.fold(issues => fail(issues.mkString(", ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).sorted == Vector(
      "entropy-payload-inverse", "raw-side-parser"))
  }
}
