/*
 * ReMoZ | manifest | SparseHuffmanArtifactPhaseSchedulerNativeContractsSpec
 *
 * - Declare all 15 physical ports and eight elaboration parameters.
 * - Match checked child and store schemas but type trusted replay separately.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the physical scheduler boundary and checked-only shared-store graph. */
class SparseHuffmanArtifactPhaseSchedulerNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "SparseHuffmanArtifactPhaseScheduler native contract"

  private def port(contract: ModuleContract, name: String): PortContract =
    contract.ports.find(_.name == name).getOrElse(
      fail("missing port " + name))

  private def bindings(payload: PayloadType): Map[String, String] =
    payload.asInstanceOf[PayloadType.Record].parameters.map(binding =>
      binding.name -> binding.value).toMap

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      issue.code + ": " + issue.message).mkString("; ")),
    identity
  )

  private val checked =
    SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16,
      validateTreeTraversal = true,
      validateCodebook = true
    )

  private val trusted =
    SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16,
      validateTreeTraversal = false,
      validateCodebook = false
    )

  private val store =
    SparseHuffmanAddressedStorageContracts.addressedStore(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16,
      useExplicitBlockRam = true
    )

  private val counter =
    SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16
    )

  private val traversal =
    SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      metadataBits = 32,
      frameIdBits = 16,
      validateTraversal = true
    )

  private val prefix =
    SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16,
      validateCodebook = true
    )

  it should "declare all 15 physical ports and eight elaboration parameters" in {
    assert(checked.identity ==
      SparseHuffmanArtifactPhaseSchedulerContracts.schedulerIdentity)
    assert(checked.category == ModuleCategory.ProtocolController)
    assert(checked.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(checked.stateScope == StateScope.Frame)
    assert(checked.stallBehavior == StallBehavior.InternallyReserved)
    assert(checked.correctness == CorrectnessClass.Exact)
    assert(checked.maxOutputPerInput.isEmpty)
    assert(checked.inverse.isEmpty)
    assert(checked.reuseScope == ReuseScope.GenericPrimitive)
    assert(checked.ports.map(_.name) == Vector(
      "descriptor",
      "histogram_read",
      "histogram_in",
      "codebook_read",
      "codebook_in",
      "tree_read",
      "tree_in",
      "entropy",
      "reuse",
      "tree",
      "symbols",
      "bits",
      "complete",
      "error",
      "busy"
    ))
    assert(checked.inputs.map(_.name) == Vector(
      "descriptor",
      "histogram_in",
      "codebook_in",
      "tree_in",
      "reuse",
      "symbols"
    ))
    assert(checked.outputs.map(_.name) == Vector(
      "histogram_read",
      "codebook_read",
      "tree_read",
      "entropy",
      "tree",
      "bits",
      "complete",
      "error",
      "busy"
    ))
    assert(CategoryContractPolicy.validate(checked).isEmpty)
    assert(parameters(checked) == Map(
      "frame-id-bits" -> "16",
      "max-code-bits" -> "127",
      "max-code-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "metadata-bits" -> "32",
      "symbol-bits" -> "7",
      "validate-codebook" -> "true",
      "validate-tree-traversal" -> "true"
    ))
  }

  it should "match checked child and store schemas but type trusted replay separately" in {
    assert(port(store, "descriptor").payload ==
      port(checked, "descriptor").payload)
    assert(port(counter, "descriptor").payload ==
      port(checked, "descriptor").payload)
    assert(port(traversal, "descriptor").payload ==
      port(checked, "descriptor").payload)
    assert(port(prefix, "descriptor").payload ==
      port(checked, "descriptor").payload)

    val checkedEdges = Vector(
      (port(store, "descriptor"), port(checked, "descriptor")),
      (port(checked, "histogram_read"), port(store, "histogram_read")),
      (port(store, "histogram_out"), port(checked, "histogram_in")),
      (port(checked, "codebook_read"), port(store, "codebook_read")),
      (port(store, "codebook_out"), port(checked, "codebook_in")),
      (port(checked, "tree_read"), port(store, "tree_read")),
      (port(store, "tree_out"), port(checked, "tree_in"))
    )
    checkedEdges.foreach { case (producer, consumer) =>
      assert(TypeCompatibility.ports(producer, consumer) ==
        TypeCompatibility.Direct)
    }

    assert(port(checked, "entropy").payload ==
      port(counter, "out").payload)
    assert(port(checked, "tree").payload ==
      port(traversal, "out").payload)
    assert(port(checked, "symbols").payload ==
      port(prefix, "in").payload)
    assert(port(checked, "bits").payload ==
      port(prefix, "out").payload)
    assert(bindings(port(checked, "reuse").payload) ==
      Map("encode-bits" -> "1", "frame-id-bits" -> "16"))
    assert(bindings(port(checked, "complete").payload)(
      "qualification") == "analysis-or-final-bit-accepted")

    assert(bindings(port(checked, "codebook_in").payload)(
      "provenance") == "local-shape-checked")
    assert(bindings(port(trusted, "codebook_in").payload)(
      "provenance") ==
        SparseHuffmanAddressedPrefixContracts.trustedCodebookProvenance)
    assert(bindings(port(checked, "tree_in").payload)(
      "provenance") ==
        SparseHuffmanAddressedStorageContracts.localTreeProvenance)
    assert(bindings(port(trusted, "tree_in").payload)(
      "provenance") ==
        SparseHuffmanAddressedStorageContracts.builderValidatedTreeProvenance)
    assert(TypeCompatibility.ports(
      port(store, "codebook_out"),
      port(trusted, "codebook_in")
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.ports(
      port(store, "tree_out"),
      port(trusted, "tree_in")
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "lock drain, completion, release, timeout, and partial-prefix semantics" in {
    assert(port(checked, "descriptor").description.contains(
      "replacement waits for completion or drained error"))
    assert(port(checked, "histogram_in").description.contains(
      "malformed-peer obligations drain"))
    assert(port(checked, "codebook_read").description.contains(
      "time-shared by entropy then prefix phases"))
    assert(port(checked, "entropy").description.contains(
      "before reuse is admitted"))
    assert(port(checked, "reuse").description.contains(
      "matching frameId"))
    assert(port(checked, "tree").description.contains(
      "complete preorder must retire"))
    assert(port(checked, "tree").description.contains(
      "do not roll back an accepted prefix"))
    assert(port(checked, "symbols").description.contains(
      "no timeout"))
    assert(port(checked, "bits").description.contains(
      "completion follows final-bit acceptance"))
    assert(port(checked, "complete").description.contains(
      "store is not released"))
    assert(port(checked, "complete").description.contains(
      "downstream byte packer is not observed"))
    assert(port(checked, "error").description.contains(
      "one error and no completion"))
    assert(port(checked, "error").description.contains(
      "withheld until every accepted histogram/codebook peer drains"))
    assert(port(checked, "error").description.contains(
      "prefixes are not rolled back"))
    assert(port(checked, "busy").description.contains(
      "including indefinite waits"))
    assert(port(checked, "busy").description.contains(
      "store release is safe"))
    assert(!checked.ports.exists(_.name == "release"))
  }

  it should "build only the checked two-node seven-edge shared-store graph" in {
    val graph = requireGraph(
      SparseHuffmanArtifactPhaseSchedulerInstanceGraphs.checkedSharedStore(
        symbolBits = 7,
        maxFrameSymbols = 4096,
        maxCodeEntries = 128,
        maxCodeBits = 127,
        metadataBits = 32,
        frameIdBits = 16,
        useExplicitBlockRam = true
      )
    )
    assert(graph.identity ==
      SparseHuffmanArtifactPhaseSchedulerInstanceGraphs
        .checkedSharedStoreIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 7)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("artifact-store", "artifact-scheduler"))
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName) == Vector(
      "artifact-store.descriptor->artifact-scheduler.descriptor",
      "artifact-scheduler.histogram_read->artifact-store.histogram_read",
      "artifact-store.histogram_out->artifact-scheduler.histogram_in",
      "artifact-scheduler.codebook_read->artifact-store.codebook_read",
      "artifact-store.codebook_out->artifact-scheduler.codebook_in",
      "artifact-scheduler.tree_read->artifact-store.tree_read",
      "artifact-store.tree_out->artifact-scheduler.tree_in"
    ))
    val schedulerIdentity = graph.registry.identities.find(
      _.instanceKey == "artifact-scheduler").get
    val scheduler = graph.registry.entry(schedulerIdentity).get.contract
    assert(parameters(scheduler)("validate-tree-traversal") == "true")
    assert(parameters(scheduler)("validate-codebook") == "true")

    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerInstanceGraphs.checkedSharedStore(
        7, 4096, 128, 127,
        validateTreeTraversal = false,
        validateCodebook = true
      ))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerInstanceGraphs.checkedSharedStore(
        7, 4096, 128, 127,
        validateTreeTraversal = true,
        validateCodebook = false
      ))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerInstanceGraphs.checkedSharedStore(
        7, 4096, 128, 127,
        validateTreeTraversal = false,
        validateCodebook = false
      ))
  }

  it should "reject unsafe bounds and incompatible capacities" in {
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        9, 4096, 128, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        7, 4096, 1, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        2, 4096, 8, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        7, Int.MaxValue, 128, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        7, 4096, 128, Int.MaxValue))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        2, 50000, 4, 50000))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        7, 4096, 128, 127, metadataBits = 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        7, 4096, 128, 127, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.reuseCommand(0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactPhaseSchedulerContracts.completion(0))

    val smaller =
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        7, 64, 32, 31, metadataBits = 32, frameIdBits = 16,
        validateTreeTraversal = true, validateCodebook = true)
    assert(TypeCompatibility.payload(
      port(checked, "descriptor").payload,
      port(smaller, "descriptor").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }
}
