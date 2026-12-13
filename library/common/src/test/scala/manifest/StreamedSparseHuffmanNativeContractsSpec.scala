/*
 * ReMoZ | manifest | StreamedSparseHuffmanNativeContractsSpec
 *
 * - Declare the exact physical ports and native category profiles.
 * - Bind the production physical widths without whole-record aliases.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks physical streams, provenance, ownership, and safe parameter bounds. */
class StreamedSparseHuffmanNativeContractsSpec extends AnyFlatSpec {
  behavior of "streamed sparse-Huffman native contracts"

  private def port(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.ports.find(_.name == name).getOrElse(
    fail(s"missing port $name on ${contract.identity}"))

  private def bindings(payload: PayloadType): Map[String, String] =
    payload.asInstanceOf[PayloadType.Record].parameters.map(binding =>
      binding.name -> binding.value).toMap

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private val symbolBits = 7
  private val maxFrameSymbols = 4096
  private val maxEntries = 128
  private val maxCodeBits = 127
  private val metadataBits = 32
  private val frameIdBits = 16

  private val histogram =
    StreamedSparseHuffmanContracts
      .boundedSparseSymbolHistogramStreamedBlockRam(
        symbolBits, maxFrameSymbols, maxEntries, frameIdBits)
  private val producer =
    StreamedSparseHuffmanContracts.sparseHuffmanArtifactProducerStreamed(
      symbolBits, maxFrameSymbols, maxEntries, maxCodeBits,
      metadataBits, frameIdBits)
  private val producedStore =
    StreamedSparseHuffmanContracts.sparseHuffmanArtifactProducedStore(
      symbolBits, maxFrameSymbols, maxEntries, maxCodeBits,
      metadataBits, frameIdBits,
      useExplicitBlockRam = true,
      registerCodebookWrites = true)
  private val finalStore =
    StreamedSparseHuffmanContracts
      .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
        symbolBits, maxFrameSymbols, maxEntries, maxCodeBits,
        metadataBits, frameIdBits,
        useExplicitBlockRam = true,
        registerCodebookWrites = true,
        deriveMetadataFromZeroSymbol = true,
        useDenseCounterHistogram = true)

  it should "declare the exact physical ports and native category profiles" in {
    assert(histogram.inputs.map(_.name) == Vector("cfg", "in"))
    assert(histogram.outputs.map(_.name) ==
      Vector("summary", "out", "error", "busy"))
    assert(producer.inputs.map(_.name) == Vector("cfg", "histogram_in"))
    assert(producer.outputs.map(_.name) == Vector(
      "store_cfg", "histogram_out", "tree_out", "codebook_out",
      "error", "busy"))
    assert(producedStore.inputs.map(_.name) == Vector(
      "cfg", "histogram_in", "histogram_read", "codebook_read",
      "tree_read", "release"))
    assert(producedStore.outputs.map(_.name) == Vector(
      "descriptor", "histogram_out", "codebook_out", "tree_out",
      "error", "busy"))
    assert(finalStore.inputs.map(_.name) == Vector(
      "cfg", "in", "histogram_read", "codebook_read",
      "tree_read", "release"))
    assert(finalStore.outputs.map(_.name) == Vector(
      "descriptor", "histogram_out", "codebook_out", "tree_out",
      "error", "busy"))

    assert(histogram.category == ModuleCategory.BitstreamEntropy)
    assert(producer.category == ModuleCategory.BitstreamEntropy)
    Seq(producedStore, finalStore).foreach { contract =>
      assert(contract.category == ModuleCategory.StorageBuffering)
      assert(contract.interfaceProfile == InterfaceProfile.AddressedStore)
    }
    Seq(histogram, producer, producedStore, finalStore).foreach { contract =>
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.isEmpty)
      assert(contract.inverse.isEmpty)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(CategoryContractPolicy.validate(contract).isEmpty)
    }
  }

  it should "bind the production physical widths without whole-record aliases" in {
    assert(bindings(port(histogram, "summary").payload) == Map(
      "entry-count-bits" -> "8",
      "frame-id-bits" -> "16",
      "max-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "state-num-bits" -> "8",
      "symbol-bits" -> "7",
      "symbol-count-bits" -> "13",
      "validation" -> "histogram-derived-canonical"
    ))
    assert(bindings(port(histogram, "out").payload) == Map(
      "address-bits" -> "7",
      "frequency-bits" -> "13",
      "max-code-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "marker-bits" -> "2",
      "symbol-bits" -> "7",
      "validation" -> "histogram-derived-canonical"
    ))
    assert(bindings(port(producer, "store_cfg").payload) == Map(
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
    assert(bindings(port(producedStore, "descriptor").payload)(
      "capture-validation") == "builder-validated-cross-stream")
    assert(bindings(port(finalStore, "cfg").payload) == Map(
      "frame-id-bits" -> "16",
      "max-frame-symbols" -> "4096",
      "metadata-bits" -> "32",
      "symbol-count-bits" -> "13"
    ))
    assert(bindings(port(producedStore, "tree_read").payload) == Map(
      "address-bits" -> "8",
      "address-kind" -> "tree-node",
      "capacity" -> "255"
    ))
    assert(bindings(port(producedStore, "release").payload)(
      "ownership-rule") == "exact-frame-id")
  }

  it should "make canonical and builder-coherent provenance explicit" in {
    assert(TypeCompatibility.payload(
      port(histogram, "out").payload,
      port(producer, "histogram_in").payload
    ) == TypeCompatibility.Direct)
    assert(bindings(port(producer, "histogram_out").payload)(
      "validation") == "builder-validated-coherent")
    assert(bindings(port(producer, "tree_out").payload)(
      "provenance") == "builder-validated")
    assert(bindings(port(producer, "codebook_out").payload)(
      "provenance") == "producer-validated-prefix-free")

    assert(TypeCompatibility.payload(
      port(producer, "histogram_in").payload,
      port(producer, "histogram_out").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      port(producer, "histogram_out").payload,
      port(producedStore, "histogram_out").payload
    ) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      port(producer, "tree_out").payload,
      port(producedStore, "tree_out").payload
    ) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      port(producer, "codebook_out").payload,
      port(producedStore, "codebook_out").payload
    ) == TypeCompatibility.Direct)

    val localDescriptor =
      SparseHuffmanAddressedStorageContracts.artifactDescriptor(
        symbolBits, maxFrameSymbols, maxEntries, metadataBits, frameIdBits)
    assert(TypeCompatibility.payload(
      port(producedStore, "descriptor").payload,
      localDescriptor
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "lock sequential publication, owned replay, overlap, and recovery" in {
    assert(port(producer, "store_cfg").description.contains("depth preflight"))
    assert(port(producer, "store_cfg").description.contains(
      "atomic publication"))
    assert(port(producer, "histogram_out").description.contains(
      "strictly sequential"))
    assert(port(producer, "busy").description.contains("no phase has a timeout"))
    assert(port(producer, "error").description.contains(
      "no store_cfg or partial artifact"))
    assert(port(histogram, "error").description.contains(
      "next clean cfg recovers"))

    Seq(producedStore, finalStore).foreach { contract =>
      assert(port(contract, "release").description.contains(
        "must not assert release.valid with any read.valid"))
      assert(port(contract, "histogram_read").description.contains(
        "no timeout"))
      assert(port(contract, "error").description.contains(
        "requires reset"))
      assert(port(contract, "busy").description.contains(
        "busy"))
    }
    assert(port(producedStore, "cfg").description.contains(
      "one next artifact may prebuild"))
    assert(port(producedStore, "busy").description.contains(
      "cfg.ready may still be high while busy"))
    assert(port(finalStore, "busy").description.contains(
      "one subsequent frame may build"))
    assert(port(finalStore, "busy").description.contains(
      "occupancy rather than the inverse of cfg.ready"))
  }

  it should "publish exact boolean implementation choices" in {
    assert(parameters(histogram) == Map(
      "frame-id-bits" -> "16",
      "histogram-storage" -> "explicit-block-ram",
      "max-code-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "symbol-bits" -> "7"
    ))
    assert(parameters(producedStore)(
      "use-explicit-block-ram") == "true")
    assert(parameters(producedStore)(
      "register-codebook-writes") == "true")
    assert(parameters(finalStore)(
      "use-explicit-block-ram") == "true")
    assert(parameters(finalStore)(
      "register-codebook-writes") == "true")
    assert(parameters(finalStore)(
      "derive-metadata-from-zero-symbol") == "true")
    assert(parameters(finalStore)(
      "use-dense-counter-histogram") == "true")
  }

  it should "build all four forward-only contracts in one registry" in {
    val contracts = Seq(histogram, producer, producedStore, finalStore)
    val registry =
      ModuleRegistry.build(contracts.map(contract => RegistryEntry(contract)))
    assert(registry.isRight)
    assert(registry.toOption.get.size == 4)
    contracts.foreach(contract =>
      assert(registry.toOption.get.resolve(contract.identity).contains(contract)))
  }

  it should "reject unsafe constructor arithmetic and invalid physical modes" in {
    val invalid = Seq[() => ModuleContract](
      () => StreamedSparseHuffmanContracts
        .boundedSparseSymbolHistogramStreamedBlockRam(
          0, 64, 16),
      () => StreamedSparseHuffmanContracts
        .boundedSparseSymbolHistogramStreamedBlockRam(
          2, 64, 5),
      () => StreamedSparseHuffmanContracts
        .boundedSparseSymbolHistogramStreamedBlockRam(
          7, Int.MaxValue, 16),
      () => StreamedSparseHuffmanContracts
        .sparseHuffmanArtifactProducerStreamed(
          31, Int.MaxValue - 1, Int.MaxValue / 2 + 1, 1),
      () => StreamedSparseHuffmanContracts
        .sparseHuffmanArtifactProducerStreamed(
          7, 4096, 128, Int.MaxValue),
      () => StreamedSparseHuffmanContracts
        .sparseHuffmanArtifactProducerStreamed(
          7, 4096, 128, 127, metadataBits = 0),
      () => StreamedSparseHuffmanContracts
        .sparseHuffmanArtifactProducerStreamed(
          7, 4096, 128, 127, frameIdBits = 0),
      () => StreamedSparseHuffmanContracts
        .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
          1, 1, 2, 1),
      () => StreamedSparseHuffmanContracts
        .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
          7, 4096, 127, 126, useDenseCounterHistogram = true),
      () => StreamedSparseHuffmanContracts
        .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
          7, 4096, 128, 127, metadataBits = 12,
          deriveMetadataFromZeroSymbol = true)
    )
    invalid.foreach(factory =>
      assertThrows[IllegalArgumentException](factory()))
  }
}
