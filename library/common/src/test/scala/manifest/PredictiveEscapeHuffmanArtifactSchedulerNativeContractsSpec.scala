/*
 * ReMoZ | manifest | PredictiveEscapeHuffmanArtifactSchedulerNativeContractsSpec
 *
 * - Declare the exact family integration boundary.
 * - Separate byte-qualified completion from explicit owner release.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the connected owner, phase, serialization, completion, and release boundary. */
class PredictiveEscapeHuffmanArtifactSchedulerNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "the connected PEH1 sparse-Huffman artifact scheduler contract"

  private val contract =
    PredictiveEscapeHuffmanArtifactSchedulerContracts.scheduler()

  private def port(name: String): PortContract =
    contract.ports.find(_.name == name).getOrElse(
      fail(s"missing parent port $name"))

  private def parameters: Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  it should "declare the exact family integration boundary" in {
    assert(contract.inputs.map(_.name) == Vector(
      "cfg", "in", "reuse", "symbols", "release"))
    assert(contract.outputs.map(_.name) == Vector(
      "artifact", "entropy", "tree_bytes", "entropy_bytes",
      "complete", "error", "busy"))
    assert(contract.category == ModuleCategory.ProtocolController)
    assert(contract.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope ==
      ReuseScope.FamilyCore("predictiveescapehuffman"))
    assert(CategoryContractPolicy.validate(contract).isEmpty)
  }

  it should "separate byte-qualified completion from explicit owner release" in {
    val completion = port("complete").payload
      .asInstanceOf[PayloadType.Record].parameters.map(binding =>
        binding.name -> binding.value).toMap
    assert(completion == Map(
      "frame-id-bits" -> "16",
      "qualification" ->
        "analysis-closed-or-final-entropy-byte-accepted"))
    assert(port("complete").description.contains(
      "never implies artifact release"))
    assert(port("release").description.contains("exact-frameId"))
    assert(port("release").description.contains("readiness proves"))
    assert(port("entropy").description.contains("acceptance enables reuse"))
    assert(port("tree_bytes").description.contains(
      "before prefix encoding starts"))
  }

  it should "build the fully native nine-edge shared-artifact data path" in {
    val graph = PredictiveEscapeHuffmanArtifactSchedulerInstanceGraphs
      .connected().fold(
        issues => fail(issues.map(issue =>
          s"${issue.code}: ${issue.message}").mkString("; ")),
        identity)
    assert(graph.identity ==
      PredictiveEscapeHuffmanArtifactSchedulerInstanceGraphs.identity)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 9)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet == Set(
      "artifact-store", "phase-scheduler", "tree-byte-serializer",
      "entropy-byte-packer"))
  }

  it should "freeze the exact production child parameters" in {
    assert(parameters == Map(
      "derive-metadata-from-zero-symbol" -> "false",
      "max-code-bits" -> "127",
      "max-code-entries" -> "128",
      "max-frame-samples" -> "4096",
      "metadata-bits" -> "32",
      "register-codebook-writes" -> "false",
      "use-dense-counter-histogram" -> "false",
      "use-explicit-block-ram" -> "true",
      "validate-codebook" -> "false",
      "validate-tree-traversal" -> "false"))
  }

  it should "reject capacities outside the PEH1 physical profile" in {
    val invalid = Seq[() => ModuleContract](
      () => PredictiveEscapeHuffmanArtifactSchedulerContracts.scheduler(
        maxFrameSamples = 1),
      () => PredictiveEscapeHuffmanArtifactSchedulerContracts.scheduler(
        maxCodeEntries = 129),
      () => PredictiveEscapeHuffmanArtifactSchedulerContracts.scheduler(
        maxCodeBits = 128),
      () => PredictiveEscapeHuffmanArtifactSchedulerContracts.scheduler(
        metadataBits = 0),
      () => PredictiveEscapeHuffmanArtifactSchedulerContracts.scheduler(
        maxCodeEntries = 127, useDenseCounterHistogram = true))
    invalid.foreach(factory =>
      assertThrows[IllegalArgumentException](factory()))
  }
}
