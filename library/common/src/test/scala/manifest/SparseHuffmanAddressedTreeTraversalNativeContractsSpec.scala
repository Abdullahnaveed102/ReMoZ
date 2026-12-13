/*
 * ReMoZ | manifest | SparseHuffmanAddressedTreeTraversalNativeContractsSpec
 *
 * - Declare the exact category ports bounds and implementation modes.
 * - Match every physical record field and retain creation addresses.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  HuffmanTreePreorderBeat,
  SparseHuffmanArtifactDescriptor
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks addressed preorder traversal, provenance, and store compatibility. */
class SparseHuffmanAddressedTreeTraversalNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "SparseHuffmanTreePreorderAddressed native contract"

  private def port(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.ports.find(_.name == name).getOrElse(
    fail("missing port " + name)
  )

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
    SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      metadataBits = 32,
      frameIdBits = 16,
      validateTraversal = true
    )

  private val trusted =
    SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      metadataBits = 32,
      frameIdBits = 16,
      validateTraversal = false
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

  it should "declare the exact category ports bounds and implementation modes" in {
    assert(checked.identity ==
      SparseHuffmanAddressedTreeTraversalContracts.traversalIdentity)
    assert(checked.category == ModuleCategory.BitstreamEntropy)
    assert(checked.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(checked.stateScope == StateScope.Frame)
    assert(checked.stallBehavior == StallBehavior.InternallyReserved)
    assert(checked.correctness == CorrectnessClass.Structural)
    assert(checked.maxOutputPerInput.contains(255))
    assert(checked.inverse.isEmpty)
    assert(checked.reuseScope == ReuseScope.GenericPrimitive)
    assert(checked.inputs.map(_.name) == Vector("descriptor", "tree_in"))
    assert(checked.outputs.map(_.name) ==
      Vector("tree_read", "out", "error", "busy"))
    assert(CategoryContractPolicy.validate(checked).isEmpty)
    assert(CategoryContractPolicy.validate(trusted).isEmpty)
    assert(parameters(checked) == Map(
      "frame-id-bits" -> "16",
      "max-code-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "metadata-bits" -> "32",
      "symbol-bits" -> "7",
      "validate-traversal" -> "true"
    ))
    assert(parameters(trusted)("validate-traversal") == "false")
  }

  it should "match every physical record field and retain creation addresses" in {
    val descriptorRtl = new SparseHuffmanArtifactDescriptor(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      metadataBits = 32,
      frameIdBits = 16
    )
    val preorderRtl = new HuffmanTreePreorderBeat(
      symbolBits = 7,
      maxCodeEntries = 128
    )

    assert(descriptorRtl.elements.keySet == Set(
      "frameId",
      "symbolCount",
      "entryCount",
      "symbolOffset",
      "stateNum",
      "nodeCount",
      "rootIndex",
      "metadata"
    ))
    assert(preorderRtl.elements.keySet == Set(
      "visitIndex",
      "sourceIndex",
      "node",
      "frameStart",
      "frameEnd"
    ))
    assert(preorderRtl.visitIndex.getWidth == 8)
    assert(preorderRtl.sourceIndex.getWidth == 8)
    assert(preorderRtl.node.symbol.getWidth == 7)
    assert(preorderRtl.node.leftIndex.getWidth == 8)
    assert(preorderRtl.node.rightIndex.getWidth == 8)

    assert(bindings(port(checked, "out").payload) == Map(
      "child-index-space" -> "creation-order-addresses",
      "marker-bits" -> "2",
      "max-code-entries" -> "128",
      "max-nodes" -> "255",
      "node-index-bits" -> "8",
      "source-index-bits" -> "8",
      "symbol-bits" -> "7",
      "topology-provenance" -> "connected-full-binary",
      "traversal-order" -> "root-left-right",
      "visit-index-bits" -> "8"
    ))
    assert(port(checked, "out").payload == port(trusted, "out").payload)
    assert(port(checked, "out").description.contains(
      "creation-order addresses"))
    assert(port(checked, "out").description.contains(
      "no descriptor identity is carried"))
  }

  it should "separate runtime local-tree checking from trusted builder provenance" in {
    val checkedInput = port(checked, "tree_in").payload
    val trustedInput = port(trusted, "tree_in").payload
    val storedTree = port(store, "tree_out").payload

    assert(bindings(checkedInput)("provenance") ==
      SparseHuffmanAddressedStorageContracts.localTreeProvenance)
    assert(bindings(trustedInput)("provenance") ==
      SparseHuffmanAddressedStorageContracts.builderValidatedTreeProvenance)
    assert(storedTree == checkedInput)
    assert(TypeCompatibility.payload(
      storedTree,
      trustedInput
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      checkedInput,
      trustedInput
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(port(checked, "tree_in").description.contains(
      "repeated addresses"))
    assert(port(trusted, "tree_in").description.contains(
      "typed deterministic-builder precondition"))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedStorageContracts.localTreeBeat(
        7, 128, "unproven-tree"))
  }

  it should "connect all three channels only in runtime validation mode" in {
    assert(port(store, "descriptor").payload ==
      port(checked, "descriptor").payload)
    assert(port(checked, "tree_read").payload ==
      port(store, "tree_read").payload)
    assert(port(store, "tree_out").payload ==
      port(checked, "tree_in").payload)

    val graph = requireGraph(
      SparseHuffmanAddressedTreeTraversalInstanceGraphs
        .runtimeValidatedScan(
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
      SparseHuffmanAddressedTreeTraversalInstanceGraphs
        .runtimeValidatedScanIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 3)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("artifact-store", "tree-traversal"))
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName) == Vector(
      "artifact-store.descriptor->tree-traversal.descriptor",
      "tree-traversal.tree_read->artifact-store.tree_read",
      "artifact-store.tree_out->tree-traversal.tree_in"
    ))

    val traversalContract = graph.registry.identities
      .find(_.instanceKey == "tree-traversal")
      .flatMap(graph.registry.entry)
      .map(_.contract)
      .getOrElse(fail("graph has no traversal"))
    assert(parameters(traversalContract)("validate-traversal") == "true")
  }

  it should "lock addressed handshake partial-output and error semantics" in {
    val descriptor = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )
    val request = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val response = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.InOrder
    )
    val frameData = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )

    assert(port(checked, "descriptor").semantics == descriptor)
    assert(port(checked, "tree_read").semantics == request)
    assert(port(checked, "tree_in").semantics == response)
    assert(port(checked, "out").semantics == frameData)
    assert(bindings(port(checked, "tree_read").payload) == Map(
      "address-bits" -> "8",
      "address-kind" -> "tree-node",
      "capacity" -> "255"
    ))
    assert(port(checked, "tree_read").description.contains(
      "following wait state"))
    assert(port(checked, "tree_read").description.contains(
      "no timeout"))
    assert(port(checked, "tree_in").description.contains(
      "address-derived markers"))
    assert(port(checked, "out").description.contains(
      "does not roll back"))
    assert(port(checked, "error").description.contains(
      "earlier prefix may have escaped without frameEnd"))
    assert(port(checked, "busy").description.contains(
      "stack-pop states"))
  }

  it should "reject unsafe capacities and distinguish altered instances" in {
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        7, 4096, 1))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        2, 4096, 8))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        7, 64, 128))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        7, Int.MaxValue, 128))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        7, 4096, 128, metadataBits = 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        7, 4096, 128, frameIdBits = 0))

    val smaller =
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        7, 64, 32, metadataBits = 32, frameIdBits = 16)
    assert(TypeCompatibility.payload(
      port(checked, "descriptor").payload,
      port(smaller, "descriptor").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      port(checked, "out").payload,
      port(smaller, "out").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }
}
