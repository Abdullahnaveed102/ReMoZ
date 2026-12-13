/*
 * ReMoZ | manifest | HpezFp32EntropyArtifactScheduler16x16NativeContractsSpec
 *
 * - Publish exact external store and scheduler payloads.
 * - Form a fully native three-node internal graph.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks HPEZ entropy reuse to canonical generic addressed-artifact types. */
class HpezFp32EntropyArtifactScheduler16x16NativeContractsSpec
    extends AnyFlatSpec {
  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name"))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name"))

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity)

  private val sourceStore = DenseSideFrameStorageContracts.frameStoreAddressed(
    16, 32, 256, 256, 16, 256, Some(0), useExplicitBlockRam = true)
  private val artifactStore =
    StreamedSparseHuffmanContracts
      .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
        16, 256, 256, 16, 265, 16,
        useExplicitBlockRam = true,
        registerCodebookWrites = false,
        deriveMetadataFromZeroSymbol = false,
        useDenseCounterHistogram = false)
  private val scheduler = SparseWideHuffmanArtifactContracts.scheduler(
    16, 256, 256, 16, 265, 16,
    validateTreeTraversal = false,
    validateCodebook = false,
    trustCoherentProducer = true)

  behavior of "HPEZ Q2 FP32 entropy-artifact native contracts"

  it should "publish exact external store and scheduler payloads" in {
    val service =
      HpezFp32EntropyArtifactScheduler16x16Contracts.service
    assert(service.category == ModuleCategory.BitstreamEntropy)
    assert(service.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(service.reuseScope == ReuseScope.FamilyCore("hpez"))
    assert(service.correctness == CorrectnessClass.Exact)
    assert(service.ports.map(_.name) == Vector(
      "descriptor", "dense_in", "reuse", "release", "dense_read",
      "artifact", "entropy", "tree", "bits", "complete", "error", "busy"))
    assert(input(service, "descriptor").payload ==
      output(sourceStore, "descriptor").payload)
    assert(input(service, "dense_in").payload ==
      output(sourceStore, "dense_out").payload)
    assert(output(service, "dense_read").payload ==
      input(sourceStore, "dense_read").payload)
    assert(output(service, "artifact").payload ==
      output(artifactStore, "descriptor").payload)
    assert(input(service, "reuse").payload == input(scheduler, "reuse").payload)
    assert(output(service, "entropy").payload ==
      output(scheduler, "entropy").payload)
    assert(output(service, "tree").payload == output(scheduler, "tree").payload)
    assert(output(service, "bits").payload == output(scheduler, "bits").payload)
    assert(output(service, "complete").payload ==
      output(scheduler, "complete").payload)
    assert(CategoryContractPolicy.validate(service).isEmpty,
      CategoryContractPolicy.validate(service).mkString("; "))
  }

  it should "form a fully native three-node internal graph" in {
    val graph = requireGraph(
      HpezFp32EntropyArtifactScheduler16x16InstanceGraphs.implementation)
    assert(graph.identity ==
      HpezFp32EntropyArtifactScheduler16x16InstanceGraphs
        .implementationIdentity)
    assert(graph.nodeCount == 3)
    assert(graph.edgeCount == 8)
    assert(graph.nativeNodeCount == 3)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").sorted == Vector(
      "dense-symbol-replay.out->huffman-artifact-store.in",
      "huffman-artifact-store.codebook_out->wide-artifact-scheduler.codebook_in",
      "huffman-artifact-store.descriptor->wide-artifact-scheduler.descriptor",
      "huffman-artifact-store.histogram_out->wide-artifact-scheduler.histogram_in",
      "huffman-artifact-store.tree_out->wide-artifact-scheduler.tree_in",
      "wide-artifact-scheduler.codebook_read->huffman-artifact-store.codebook_read",
      "wide-artifact-scheduler.histogram_read->huffman-artifact-store.histogram_read",
      "wide-artifact-scheduler.tree_read->huffman-artifact-store.tree_read"))

    val contracts = Vector(
      HpezFp32EntropyArtifactScheduler16x16Contracts.service) ++
      graph.registry.identities.flatMap(identity =>
        graph.registry.entry(identity).map(_.contract))
    val registry = ModuleRegistry.build(contracts.map(RegistryEntry(_)))
    assert(registry.isRight,
      registry.left.toOption.getOrElse(Vector.empty).mkString("; "))
  }
}
