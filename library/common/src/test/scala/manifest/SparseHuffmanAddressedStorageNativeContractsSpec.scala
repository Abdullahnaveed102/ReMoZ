/*
 * ReMoZ | manifest | SparseHuffmanAddressedStorageNativeContractsSpec
 *
 * - Declare every physical stream, ownership, and addressed replay port.
 * - Preserve exact physical capacities and local validation provenance.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the physical ownership, provenance, and replay contract of the store. */
class SparseHuffmanAddressedStorageNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "SparseHuffmanArtifactStoreAddressed native contract"

  private def port(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.ports.find(_.name == name).getOrElse(
    fail(s"missing port $name"))

  private def bindings(payload: PayloadType): Map[String, String] =
    payload.asInstanceOf[PayloadType.Record].parameters.map(binding =>
      binding.name -> binding.value).toMap

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private val contract =
    SparseHuffmanAddressedStorageContracts.addressedStore(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16,
      useExplicitBlockRam = true,
      registerCodebookWrites = true
    )

  it should "declare every physical stream, ownership, and addressed replay port" in {
    assert(contract.identity ==
      SparseHuffmanAddressedStorageContracts.storeIdentity)
    assert(contract.category == ModuleCategory.StorageBuffering)
    assert(contract.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.isEmpty)
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.inputs.map(_.name) == Vector(
      "cfg",
      "histogram_in",
      "codebook_in",
      "tree_in",
      "histogram_read",
      "codebook_read",
      "tree_read",
      "release"
    ))
    assert(contract.outputs.map(_.name) == Vector(
      "descriptor",
      "histogram_out",
      "codebook_out",
      "tree_out",
      "error"
    ))
    assert(CategoryContractPolicy.validate(contract).isEmpty)
  }

  it should "preserve exact physical capacities and local validation provenance" in {
    assert(bindings(port(contract, "cfg").payload) == Map(
      "entry-count-bits" -> "8",
      "frame-id-bits" -> "16",
      "max-code-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "max-nodes" -> "255",
      "metadata-bits" -> "32",
      "node-count-bits" -> "8",
      "node-index-bits" -> "8",
      "state-num-bits" -> "8",
      "symbol-bits" -> "7",
      "symbol-count-bits" -> "13"
    ))
    assert(bindings(port(contract, "descriptor").payload)(
      "capture-validation") == "local-structural-only")
    assert(bindings(port(contract, "histogram_in").payload)(
      "validation") == "unchecked-load-candidate")
    assert(bindings(port(contract, "histogram_out").payload)(
      "validation") == "store-checked")
    assert(bindings(port(contract, "codebook_in").payload)(
      "provenance") == "unchecked-load-candidate")
    assert(bindings(port(contract, "codebook_out").payload)(
      "provenance") == "local-shape-checked")
    assert(bindings(port(contract, "tree_in").payload)(
      "provenance") == "unchecked-load-candidate")
    assert(bindings(port(contract, "tree_out").payload)(
      "provenance") == "local-shape-checked")
    assert(TypeCompatibility.payload(
      port(contract, "histogram_in").payload,
      port(contract, "histogram_out").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      port(contract, "codebook_in").payload,
      port(contract, "codebook_out").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      port(contract, "tree_in").payload,
      port(contract, "tree_out").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "keep unchecked stored artifacts incompatible with trusted builders" in {
    val storedCodebook = port(contract, "codebook_out").payload
    val builderCodebook = MsbHuffmanContracts.huffmanCodebook(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      frameIdBits = 16
    )
    val storedTree = port(contract, "tree_out").payload
    val builderTree = SparseHuffmanArtifactContracts.creationOrderTree(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      frameIdBits = 16
    )

    val codebookCompatibility =
      TypeCompatibility.payload(storedCodebook, builderCodebook)
    val treeCompatibility =
      TypeCompatibility.payload(storedTree, builderTree)
    assert(codebookCompatibility.isInstanceOf[TypeCompatibility.Incompatible])
    assert(treeCompatibility.isInstanceOf[TypeCompatibility.Incompatible])
    assert(port(contract, "codebook_in").description.contains(
      "prefix-freeness"))
    assert(port(contract, "tree_in").description.contains(
      "unique-parent reachability"))
    assert(port(contract, "codebook_out").description.contains(
      "without upgrading"))
  }

  it should "lock request response release and mixed error semantics" in {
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
    Seq("histogram_read", "codebook_read", "tree_read").foreach(name =>
      assert(port(contract, name).semantics == request))
    Seq("histogram_out", "codebook_out", "tree_out").foreach(name =>
      assert(port(contract, name).semantics == response))
    assert(bindings(port(contract, "histogram_read").payload) ==
      Map(
        "address-bits" -> "7",
        "address-kind" -> "histogram-entry",
        "capacity" -> "128"
      ))
    assert(bindings(port(contract, "tree_read").payload) ==
      Map(
        "address-bits" -> "8",
        "address-kind" -> "tree-node",
        "capacity" -> "255"
      ))
    assert(bindings(port(contract, "release").payload)(
      "ownership-rule") == "exact-frame-id")
    assert(port(contract, "release").semantics.boundary ==
      BoundarySemantics.Configuration)
    assert(port(contract, "release").description.contains(
      "every request and response port idle"))
    assert(port(contract, "release").description.contains(
      "must not assert release and any read valid together"))
    assert(port(contract, "histogram_read").description.contains(
      "no timeout"))
    assert(port(contract, "histogram_out").description.contains(
      "two cycles later"))
    assert(port(contract, "error").semantics.boundary ==
      BoundarySemantics.Frame)
    assert(port(contract, "error").semantics.ordering ==
      OrderingSemantics.Unordered)
    assert(port(contract, "error").description.contains(
      "load faults abort partial capture"))
    assert(port(contract, "error").description.contains(
      "release mismatch retain"))
  }

  it should "make all implementation choices authoritative and reject unsafe bounds" in {
    assert(parameters(contract) == Map(
      "frame-id-bits" -> "16",
      "max-code-bits" -> "127",
      "max-code-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "metadata-bits" -> "32",
      "register-codebook-writes" -> "true",
      "symbol-bits" -> "7",
      "use-block-ram-hint" -> "false",
      "use-explicit-block-ram" -> "true"
    ))

    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedStorageContracts.addressedStore(
        7, 4096, 1, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedStorageContracts.addressedStore(
        2, 4096, 8, 7))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedStorageContracts.addressedStore(
        7, 64, 128, 7))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedStorageContracts.addressedStore(
        7, Int.MaxValue, 128, 7))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedStorageContracts.addressedStore(
        7, 4096, 128, Int.MaxValue))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedStorageContracts.addressedStore(
        7, 4096, 128, 7, metadataBits = 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedStorageContracts.addressedStore(
        7, 4096, 128, 7, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedStorageContracts.addressedStore(
        7, 4096, 128, 7,
        useBlockRamHint = true,
        useExplicitBlockRam = true))
  }
}
