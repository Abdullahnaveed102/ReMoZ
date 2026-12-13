/*
 * ReMoZ | manifest | SparseHuffmanAddressedPrefixNativeContractsSpec
 *
 * - Declare every physical client port and no direct inverse.
 * - Type checked and trusted codebook provenance differently.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the physical client boundary and the checked-only store graph. */
class SparseHuffmanAddressedPrefixNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "SparseHuffmanPrefixEncoderReadClient native contract"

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
    SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16,
      validateCodebook = true
    )

  private val trusted =
    SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16,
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

  it should "declare every physical client port and no direct inverse" in {
    assert(checked.identity ==
      SparseHuffmanAddressedPrefixContracts.clientIdentity)
    assert(checked.category == ModuleCategory.BitstreamEntropy)
    assert(checked.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(checked.stateScope == StateScope.Frame)
    assert(checked.stallBehavior == StallBehavior.InternallyReserved)
    assert(checked.correctness == CorrectnessClass.Exact)
    assert(checked.maxOutputPerInput.contains(127))
    assert(checked.inverse.isEmpty)
    assert(checked.reuseScope == ReuseScope.GenericPrimitive)
    assert(checked.inputs.map(_.name) ==
      Vector("descriptor", "codebook_in", "in"))
    assert(checked.outputs.map(_.name) ==
      Vector("codebook_read", "out", "error", "busy"))
    assert(CategoryContractPolicy.validate(checked).isEmpty)
    assert(parameters(checked) == Map(
      "frame-id-bits" -> "16",
      "max-code-bits" -> "127",
      "max-code-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "metadata-bits" -> "32",
      "symbol-bits" -> "7",
      "validate-codebook" -> "true"
    ))
  }

  it should "type checked and trusted codebook provenance differently" in {
    assert(port(store, "descriptor").payload ==
      port(checked, "descriptor").payload)
    assert(port(checked, "codebook_read").payload ==
      port(store, "codebook_read").payload)
    assert(port(store, "codebook_out").payload ==
      port(checked, "codebook_in").payload)
    assert(bindings(port(checked, "codebook_in").payload)(
      "provenance") == "local-shape-checked")
    assert(bindings(port(trusted, "codebook_in").payload)(
      "provenance") ==
        SparseHuffmanAddressedPrefixContracts.trustedCodebookProvenance)

    assert(TypeCompatibility.ports(
      port(store, "codebook_out"),
      port(checked, "codebook_in")
    ) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      port(store, "codebook_out").payload,
      port(trusted, "codebook_in").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(ModuleInstanceIdentity.requireForContract("checked", checked)
      .parameterSet !=
      ModuleInstanceIdentity.requireForContract("trusted", trusted)
        .parameterSet)
    assert(port(trusted, "codebook_in").description.contains(
      "statically trusted prefix-free producer"))
    assert(port(trusted, "codebook_in").description.contains(
      "prefix-freeness is not checked in RTL"))
  }

  it should "lock addressed request lifecycle and non-atomic error semantics" in {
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
    assert(port(checked, "codebook_read").semantics == request)
    assert(port(checked, "codebook_in").semantics == response)
    assert(port(checked, "codebook_read").description.contains(
      "cannot transfer on the request acceptance edge"))
    assert(port(checked, "codebook_read").description.contains(
      "must drain before that fault is reported"))
    assert(port(checked, "descriptor").description.contains(
      "neither compared nor propagated"))
    assert(port(checked, "in").description.contains("no timeout"))
    assert(port(checked, "out").description.contains(
      "does not roll back"))
    assert(port(checked, "error").description.contains(
      "descriptor-only error pulse"))
    assert(port(checked, "error").description.contains(
      "reopen it on the following cycle"))
    assert(port(checked, "error").description.contains(
      "held pending"))
    assert(port(checked, "error").description.contains(
      "until that response drains"))
    assert(port(checked, "busy").description.contains(
      "no store release"))
    assert(port(checked, "busy").description.contains(
      "pending-response error drain"))
    assert(bindings(port(checked, "out").payload)(
      "max-bits") == (4096 * 127).toString)
  }

  it should "build only the checked two-node three-edge store graph" in {
    val graph = requireGraph(
      SparseHuffmanAddressedPrefixInstanceGraphs.checkedPrefixEncode(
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
      SparseHuffmanAddressedPrefixInstanceGraphs.checkedPrefixEncodeIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 3)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("artifact-store", "prefix-read-client"))
    assert(!graph.registry.identities.exists(_.module.value.contains(
      "huffman-prefix-encoder-addressed")))
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName) == Vector(
      "artifact-store.descriptor->prefix-read-client.descriptor",
      "prefix-read-client.codebook_read->artifact-store.codebook_read",
      "artifact-store.codebook_out->prefix-read-client.codebook_in"
    ))
    val clientIdentity = graph.registry.identities.find(
      _.instanceKey == "prefix-read-client").get
    val client = graph.registry.entry(clientIdentity).get.contract
    assert(parameters(client)("validate-codebook") == "true")
  }

  it should "reject unsafe constructor bounds and capacity products" in {
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        9, 4096, 128, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        7, 4096, 1, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        2, 4096, 8, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        7, Int.MaxValue, 128, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        7, 4096, 128, Int.MaxValue))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        2, 50000, 4, 50000))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        7, 4096, 128, 127, metadataBits = 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        7, 4096, 128, 127, frameIdBits = 0))

    val smaller =
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        7, 64, 32, 31, metadataBits = 32, frameIdBits = 16,
        validateCodebook = true)
    assert(TypeCompatibility.payload(
      port(checked, "descriptor").payload,
      port(smaller, "descriptor").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }
}
