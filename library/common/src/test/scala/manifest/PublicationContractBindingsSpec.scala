/*
 * ReMoZ | manifest | PublicationContractBindingsSpec
 *
 * - Bind the complete block-statistics category.
 * - Cover selected integer and floating datatype profiles explicitly.
 */

package modularhwcomp.manifest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

import modularhwcomp.manifest.registry.PublicationContractRegistry
import modularhwcomp.manifest.schema.{InterfaceProfile, ModuleCategory}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the incremental executable catalog and the complete statistics slice. */
class PublicationContractBindingsSpec extends AnyFlatSpec {
  behavior of "publication contract bindings"

  private def workspaceRoot: Path =
    Iterator.iterate(Paths.get("").toAbsolutePath.normalize)(_.getParent)
      .takeWhile(_ != null)
      .find(path => Files.isRegularFile(path.resolve(
        "evaluation/config/publication_contract_bindings.tsv")))
      .getOrElse(fail("cannot locate canonical publication binding table"))

  it should "bind the complete block-statistics category" in {
    val registry = BlockStatisticsPublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )
    assert(registry.sourceTypes == Vector(
      "BitWidthDetector",
      "FloatingSequentialBlockMinMax",
      "SequentialBlockMinMax"
    ))
    assert(registry.size == 15)
    assert(registry.bindings.forall(
      _.contract.category == ModuleCategory.PredictionStatistics))
    assert(registry.bindings.forall(
      _.contract.interfaceProfile == InterfaceProfile.BlockTransform))
  }

  it should "cover selected integer and floating datatype profiles explicitly" in {
    val byType = BlockStatisticsPublicationBindings.bindings.groupBy(_.sourceType)
    val integerProfiles = Set(
      "uint8", "uint16", "uint32", "sint8", "sint16", "sint32")
    val floatingProfiles = Set("ieee_binary16", "bfloat16", "ieee_binary32")
    assert(byType("SequentialBlockMinMax").map(_.profileId).toSet == integerProfiles)
    assert(byType("BitWidthDetector").map(_.profileId).toSet == integerProfiles)
    assert(byType("FloatingSequentialBlockMinMax").map(_.profileId).toSet ==
      floatingProfiles)
    assert(byType("SequentialBlockMinMax").forall(
      _.parameterSet.bindings.contains("max-block-size" -> "64")))
    assert(byType("FloatingSequentialBlockMinMax").forall(
      _.parameterSet.bindings.contains("max-block-size" -> "128")))
  }

  it should "bind the complete public prediction category" in {
    val registry = PredictionPublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )
    assert(registry.sourceTypes == Vector(
      "Binary32LinearCombinationRne",
      "Binary32RationalLinearCombinationRne",
      "Binary32RestrictionPairAddRne",
      "Binary32TridiagonalRowApplyRne",
      "Binary32WeightedInterpolationAddRne",
      "DeltaDecoder",
      "DeltaEncoder",
      "UnitDelayPredictionErrorDecoder",
      "UnitDelayPredictionErrorEncoder"
    ))
    assert(registry.size == 9)
    assert(registry.bindings.forall(
      _.contract.category == ModuleCategory.PredictionStatistics))
    assert(registry.bindings.map(_.contract.interfaceProfile).toSet == Set(
      InterfaceProfile.BeatTransform,
      InterfaceProfile.FrameTransform))

    val byType = registry.bindings.groupBy(_.sourceType)
    assert(byType("Binary32LinearCombinationRne").head.parameterSet.bindings
      .contains("max-terms" -> "6"))
    assert(byType("Binary32RationalLinearCombinationRne").head.parameterSet.bindings
      .contains("max-terms" -> "6"))
    Vector("DeltaDecoder", "DeltaEncoder").foreach { sourceType =>
      assert(byType(sourceType).head.parameterSet.bindings
        .contains("sample-bits" -> "32"))
    }
    Vector(
      "UnitDelayPredictionErrorDecoder",
      "UnitDelayPredictionErrorEncoder").foreach { sourceType =>
      assert(byType(sourceType).head.parameterSet.bindings
        .contains("format" -> "uint16"))
    }
  }

  it should "bind the complete public block-orchestration category" in {
    val registry = BlockOrchestrationPublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )
    assert(registry.sourceTypes == Vector(
      "AddressedStencilContextGatherer",
      "BlockCollector",
      "BlockExpander",
      "BlockScheduler",
      "FramedStaticPermutation",
      "StaticIndexLevelScheduler",
      "StaticStencilScheduler"
    ))
    assert(registry.size == 35)
    val byType = registry.bindings.groupBy(_.sourceType)
    val scalarProfiles = Set(
      "opaque_byte8", "uint8", "uint16", "uint32", "sint8", "sint16",
      "sint32", "ieee_binary16", "bfloat16", "ieee_binary32")
    Vector("BlockCollector", "BlockExpander", "BlockScheduler").foreach {
      sourceType =>
        assert(byType(sourceType).map(_.profileId).toSet == scalarProfiles)
        assert(byType(sourceType).forall(
          _.parameterSet.bindings.contains("max-block-size" -> "64")))
    }
    assert(byType("FramedStaticPermutation").map(_.profileId).toSet == Set(
      "ieee_binary32_mgard_shuffle64",
      "ieee_binary32_mgard_unshuffle64"))
    assert(byType("AddressedStencilContextGatherer").head.parameterSet.bindings
      .contains("schedule-length" -> "255"))
    assert(byType("StaticIndexLevelScheduler").head.parameterSet.bindings
      .contains("level-count" -> "7"))
    assert(byType("StaticStencilScheduler").head.parameterSet.bindings
      .contains("max-operands" -> "6"))
  }
  it should "bind the complete public infrastructure category" in {
    val registry = InfrastructurePublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )
    assert(registry.sourceTypes == Vector(
      "AddressedByteStore",
      "ElasticBuffer",
      "ExplicitBlockRam1R1WModule",
      "FramePassThrough",
      "FramedSampleGuard",
      "PrefetchedAddressedByteStore",
      "StoredBitCodecRoundTripController",
      "SynchronousByteStore",
      "SynchronousScalarFifo"
    ))
    assert(registry.size == 45)

    val categoryByType = registry.bindings.groupBy(_.sourceType).map {
      case (sourceType, rows) => sourceType -> rows.map(_.contract.category).toSet
    }
    assert(categoryByType("AddressedByteStore") ==
      Set(ModuleCategory.StorageBuffering))
    assert(categoryByType("PrefetchedAddressedByteStore") ==
      Set(ModuleCategory.StorageBuffering))
    assert(categoryByType("ElasticBuffer") ==
      Set(ModuleCategory.StorageBuffering))
    assert(categoryByType("ExplicitBlockRam1R1WModule") ==
      Set(ModuleCategory.StorageBuffering))
    assert(categoryByType("SynchronousByteStore") ==
      Set(ModuleCategory.StorageBuffering))
    assert(categoryByType("SynchronousScalarFifo") ==
      Set(ModuleCategory.StorageBuffering))
    assert(categoryByType("FramePassThrough") ==
      Set(ModuleCategory.InterfaceAdapter))
    assert(categoryByType("FramedSampleGuard") ==
      Set(ModuleCategory.InterfaceAdapter))
    assert(categoryByType("StoredBitCodecRoundTripController") ==
      Set(ModuleCategory.ProtocolController))
  }

  it should "preserve every advertised scalar pattern in infrastructure profiles" in {
    val expectedProfiles = Set(
      "opaque_byte8", "uint8", "uint16", "uint32", "sint8", "sint16",
      "sint32", "ieee_binary16", "bfloat16", "ieee_binary32")
    val byType = InfrastructurePublicationBindings.bindings.groupBy(_.sourceType)
    Vector(
      "ExplicitBlockRam1R1WModule",
      "FramedSampleGuard",
      "StoredBitCodecRoundTripController",
      "SynchronousScalarFifo"
    ).foreach { sourceType =>
      assert(byType(sourceType).map(_.profileId).toSet == expectedProfiles)
    }
    assert(byType("AddressedByteStore").head.parameterSet.bindings.contains(
      "depth" -> "4096"))
    assert(byType("PrefetchedAddressedByteStore").head.parameterSet.bindings.contains(
      "enable-sequential-prefetch" -> "true"))
    assert(byType("ElasticBuffer").head.parameterSet.bindings.contains(
      "isolate-ready" -> "true"))
    assert(byType("StoredBitCodecRoundTripController").forall(
      _.parameterSet.bindings.contains("max-frame-bytes" -> "4096")))
  }

  it should "bind every semantic-frame-storage source and its floating reciprocal" in {
    val registry = SemanticFrameStoragePublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )
    assert(registry.sourceTypes == Vector(
      "DenseSideFrameReader",
      "DenseSideFrameReaderAddressed",
      "DenseSideFrameStoreAddressed",
      "DenseSideFrameWriter",
      "FloatingDomainBlockArtifactStoreAddressed",
      "FloatingDomainBlockReplayAddressed",
      "FramedAddressedScratchpad",
      "MappedBlockArtifactStoreAddressed",
      "RawBlockArtifactStoreAddressed",
      "SparseHuffmanArtifactStoreAddressed"
    ))
    assert(registry.size == 14)
    assert(registry.bindings.forall(
      _.contract.category == ModuleCategory.StorageBuffering))
    assert(registry.bindings.map(_.contract.interfaceProfile).toSet == Set(
      InterfaceProfile.FrameTransform,
      InterfaceProfile.AddressedStore,
      InterfaceProfile.BlockTransform))
    val byType = registry.bindings.groupBy(_.sourceType)
    val floatingProfiles = Set(
      "ieee_binary16_b64_side16", "bfloat16_b64_side16",
      "ieee_binary32_b64_side16")
    assert(byType("FloatingDomainBlockArtifactStoreAddressed")
      .map(_.profileId).toSet == floatingProfiles)
    assert(byType("FloatingDomainBlockReplayAddressed")
      .map(_.profileId).toSet == floatingProfiles)
  }

  it should "bind the complete public quantization-arithmetic category" in {
    val registry = QuantizationArithmeticPublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )
    assert(registry.sourceTypes == Vector(
      "BankedBlockStepDequantizer",
      "Binary32AddSubRne",
      "Binary32AddSubRneIterative",
      "Binary32Binary64AbsoluteErrorChecker",
      "Binary32DivRne",
      "Binary32ExactAbsoluteErrorChecker",
      "Binary32LinearDequantizerRne",
      "Binary32LinearQuantizerRna",
      "Binary32MulRne",
      "Binary32MulRneIterative",
      "Binary32NonnegativeFloor",
      "Binary32OddLatticeRadiusDeriver",
      "Binary32SignedCoefficientScaleAddRne",
      "Binary32TridiagonalSolveRne",
      "Binary64AddSubRneIterative",
      "Binary64DivRne",
      "Binary64MulRne",
      "Binary64SymmetricLiftingUpdate",
      "CcsdsPredictionErrorMapper",
      "CcsdsPredictionErrorUnmapper",
      "EarlyTerminatingCheckedUnsignedProductToSigned64",
      "FramedBinary32LinearDequantizerRne",
      "FramedBinary32LinearQuantizerRna",
      "IterativeAsymmetricUnsignedDivider",
      "IterativeCheckedOddLatticeQuantizer",
      "IterativeCheckedUnsignedProductToSigned64",
      "IterativeUnsignedDivider",
      "ParallelIterativeBlockStepQuantizer",
      "PipelinedUnsignedMultiplier32",
      "ZeroAnchorBlockDequantizer",
      "ZeroAnchorBlockQuantizer"
    ))
    assert(registry.size == 31)
    assert(registry.bindings.groupBy(_.sourceType).values.forall(_.size == 1))
    assert(registry.bindings.map(_.contract.category).toSet == Set(
      ModuleCategory.QuantizationTransform,
      ModuleCategory.ProtocolController))
    assert(registry.bindings.map(_.contract.interfaceProfile).toSet == Set(
      InterfaceProfile.BeatTransform,
      InterfaceProfile.BlockTransform,
      InterfaceProfile.FrameTransform,
      InterfaceProfile.ProtocolControl))

    val byType = registry.bindings.groupBy(_.sourceType)
    assert(byType("Binary32NonnegativeFloor").head.parameterSet.bindings
      .contains("output-bits" -> "17"))
    assert(byType("Binary32TridiagonalSolveRne").head.parameterSet.bindings
      .contains("max-order" -> "64"))
    assert(byType("IterativeAsymmetricUnsignedDivider").head.parameterSet.bindings
      .contains("dividend-bits" -> "64"))
    assert(byType("ParallelIterativeBlockStepQuantizer").head.parameterSet.bindings
      .contains("parallel-lanes" -> "8"))
  }

  it should "bind the reversible coding and entropy slice explicitly" in {
    val registry = ReversibleCodingPublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )
    assert(registry.sourceTypes == Vector(
      "BlockOffsetDecoder",
      "BlockOffsetEncoder",
      "DenseSideJoiner",
      "DenseSideSplitter",
      "MsbFixedFieldPacker",
      "MsbFixedFieldParser",
      "PositionFlagBitmapPacker",
      "PositionFlagBitmapParser",
      "SerialFixedWidthBlockPacker",
      "SerialFixedWidthBlockUnpacker",
      "SmallDictionaryDecoder",
      "SmallDictionaryEncoder",
      "ZeroBitmapCompactor",
      "ZeroBitmapJoiner",
      "ZeroBitmapSplitter"
    ))
    assert(registry.size == 15)
    assert(registry.bindings.groupBy(_.sourceType).values.forall(_.size == 1))
    assert(registry.bindings.forall(
      _.contract.category == ModuleCategory.BitstreamEntropy))
    assert(registry.bindings.map(_.contract.interfaceProfile).toSet == Set(
      InterfaceProfile.BeatTransform,
      InterfaceProfile.BlockTransform,
      InterfaceProfile.FrameTransform))

    val byType = registry.bindings.groupBy(_.sourceType)
    assert(byType("DenseSideSplitter").head.parameterSet.bindings.toSet == Set(
      "dense-bits" -> "7", "side-bits" -> "16"))
    assert(byType("SerialFixedWidthBlockPacker").head.parameterSet.bindings
      .contains("code-meaning" -> "exact-minimum-offset"))
    assert(byType("MsbFixedFieldPacker").head.parameterSet.bindings
      .contains("field-width" -> "2"))
    assert(byType("PositionFlagBitmapPacker").head.parameterSet.bindings
      .contains("max-positions" -> "64"))
    assert(byType("SmallDictionaryEncoder").head.parameterSet.bindings
      .contains("maximum-entries" -> "8"))
    assert(byType("ZeroBitmapCompactor").head.parameterSet.bindings
      .contains("zero-predicate" -> "all-zero-stored-pattern"))
  }

  it should "bind the complete reciprocal Rice field slice explicitly" in {
    val registry = RiceCodingPublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity)
    assert(registry.sourceTypes == Vector(
      "RiceFixedRemainderDecoder",
      "RiceFixedRemainderEncoder",
      "RiceMappedValueJoiner",
      "RiceMappedValueSplitter",
      "RiceUnaryQuotientDecoder",
      "RiceUnaryQuotientEncoder"))
    assert(registry.size == 6)
    assert(registry.bindings.groupBy(_.sourceType).values.forall(_.size == 1))
    assert(registry.bindings.forall(
      _.contract.category == ModuleCategory.BitstreamEntropy))
    assert(registry.bindings.forall(
      _.contract.interfaceProfile == InterfaceProfile.FrameTransform))
    assert(registry.bindings.forall(_.parameterSet.bindings.toSet == Set(
      "format" -> "uint16",
      "frame-id-bits" -> "16",
      "lanes" -> "1",
      "max-codes" -> "63",
      "max-k" -> "13")))
  }

  it should "bind the connected owned Huffman path at one exact profile" in {
    val registry = HuffmanOwnedPathPublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity)
    assert(registry.sourceTypes == Vector(
      "BoundedSparseSymbolHistogramStreamedBlockRam",
      "MsbByteToEntropyBit",
      "MsbEntropyBitToByte",
      "SparseHuffmanArtifactPhaseScheduler",
      "SparseHuffmanArtifactProducedStore",
      "SparseHuffmanArtifactProducerStreamed",
      "SparseHuffmanEntropyBitCountAddressed",
      "SparseHuffmanPrefixEncoderReadClient",
      "SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram",
      "SparseHuffmanTreePreorderAddressed"))
    assert(registry.size == 10)
    assert(registry.bindings.groupBy(_.sourceType).values.forall(_.size == 1))
    assert(registry.bindings.map(_.contract.category).toSet == Set(
      ModuleCategory.BitstreamEntropy,
      ModuleCategory.StorageBuffering,
      ModuleCategory.ProtocolController,
      ModuleCategory.InterfaceAdapter))
    assert(registry.bindings.forall(_.profileId ==
      "peh1_symbol7_frame4096_entries128_bits127"))
    val byType = registry.bindings.groupBy(_.sourceType)
    assert(byType("SparseHuffmanArtifactPhaseScheduler").head
      .parameterSet.bindings.contains("validate-codebook" -> "false"))
    assert(byType("SparseHuffmanArtifactProducedStore").head
      .parameterSet.bindings.contains("use-explicit-block-ram" -> "true"))
    assert(byType("MsbEntropyBitToByte").head
      .parameterSet.bindings.contains("max-bits" -> "520192"))
  }

  it should "complete the connected SInt32 Delta-VarInt reciprocal path" in {
    val registry = DeltaVarIntCompletionPublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity)
    assert(registry.sourceTypes == Vector(
      "BytePacker",
      "ByteUnpacker",
      "Uleb128Decoder",
      "Uleb128Encoder",
      "ZigZagDecoder",
      "ZigZagEncoder"))
    assert(registry.size == 6)
    assert(registry.bindings.forall(_.profileId == "sint32_code33_bus4"))
    assert(registry.bindings.map(_.contract.category).toSet == Set(
      ModuleCategory.InterfaceAdapter,
      ModuleCategory.QuantizationTransform,
      ModuleCategory.BitstreamEntropy))
    assert(registry.bindings.forall(
      _.contract.interfaceProfile == InterfaceProfile.FrameTransform))
    val byType = registry.bindings.groupBy(_.sourceType)
    Vector("ZigZagDecoder", "ZigZagEncoder", "Uleb128Decoder",
      "Uleb128Encoder").foreach { sourceType =>
      assert(byType(sourceType).head.parameterSet.bindings.contains(
        "code-bits" -> "33"))
    }
    assert(byType("BytePacker").head.parameterSet.bindings.toSet == Set(
      "format" -> "modularhwcomp.format.uleb128.uint-33",
      "out-bytes" -> "4"))
    assert(byType("ByteUnpacker").head.parameterSet.bindings.toSet == Set(
      "format" -> "modularhwcomp.format.uleb128.uint-33",
      "in-bytes" -> "4"))
    assert(DeltaVarIntInstanceGraphs.roundTrip(32, 4).isRight)
  }

  it should "bind all selected-codec adapter source types at exact profiles" in {
    val registry = SelectedAdapterPublicationBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity)
    assert(registry.sourceTypes == Vector(
      "Binary32ToSignedInt64Rna",
      "Binary64FiniteToBinary32Rne",
      "Binary64ToSignedInt64Rne",
      "BoundedStoredWordCutJoiner",
      "BoundedStoredWordCutSplitter",
      "ByteStreamToLsbWord",
      "DecoupledFork2",
      "FixedInt32LittleEndianParser",
      "FixedInt32LittleEndianSerializer",
      "FramedCodeToSampleAdapter",
      "FramedSampleToCodeAdapter",
      "LsbWordToByteStream",
      "PositiveBinary64ToUInt32",
      "PositiveUInt32ToBinary64",
      "SignedInt64ToBinary32Rne",
      "UnsignedInt64ToBinary64Rne"))
    assert(registry.size == 16)
    assert(registry.bindings.groupBy(_.sourceType).values.forall(_.size == 1))
    assert(registry.bindings.map(_.contract.category).toSet == Set(
      ModuleCategory.InterfaceAdapter,
      ModuleCategory.StorageBuffering))
    assert(registry.bindings.map(_.contract.interfaceProfile).toSet == Set(
      InterfaceProfile.BeatTransform,
      InterfaceProfile.FrameTransform,
      InterfaceProfile.FormatBoundary))

    val byType = registry.bindings.groupBy(_.sourceType)
    assert(byType("BoundedStoredWordCutSplitter").head.parameterSet.bindings
      .toSet == Set(
        "maximum-right-width" -> "31",
        "minimum-right-width" -> "16",
        "source-format" -> "ieee-binary32",
        "word-width" -> "32"))
    assert(byType("DecoupledFork2").head.parameterSet.bindings
      .contains("boundary" -> "frame"))
    assert(byType("FixedInt32LittleEndianParser").head.parameterSet.bindings
      .contains("max-items" -> "4096"))
    assert(byType("FramedCodeToSampleAdapter").head.parameterSet.bindings
      .contains("format" -> "ieee-binary32"))
  }

  it should "publish graph rules only for exact reciprocal adapter pairs" in {
    assert(SelectedAdapterInstanceGraphs.fixedInt32RoundTrip().isRight)
    assert(SelectedAdapterInstanceGraphs.framedCodeSampleRoundTrip().isRight)
    assert(BoundedStoredWordCutInstanceGraphs.roundTrip(
      modularhwcomp.api.ScalarFormat.binary32,
      modularhwcomp.adapters.AlpRdStoredWordCutParameters.binary32).isRight)
    assert(LsbWordByteInstanceGraphs.storageNormalizationPath.isRight)
    assert(PositiveUInt32Binary64InstanceGraphs
      .restrictedPositiveDomainPath.isRight)

    val byType = SelectedAdapterPublicationBindings.bindings
      .groupBy(_.sourceType)
    Vector(
      "Binary32ToSignedInt64Rna",
      "SignedInt64ToBinary32Rne",
      "Binary64FiniteToBinary32Rne",
      "Binary64ToSignedInt64Rne",
      "UnsignedInt64ToBinary64Rne").foreach { sourceType =>
        assert(byType(sourceType).head.contract.inverse.isEmpty)
    }
  }

  it should "combine existing slices without duplicate source-profile keys" in {
    val registry = PublicationContractBindings.registry.fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )
    assert(registry.sourceTypes.size == 148)
    assert(registry.size == 254)
    assert(registry.bindings.map(_.key).distinct.size == registry.size)
  }

  it should "match the checked-in canonical table byte for byte" in {
    val path = workspaceRoot.resolve(
      "evaluation/config/publication_contract_bindings.tsv")
    val retained = new String(Files.readAllBytes(path), StandardCharsets.UTF_8)
    assert(retained == PublicationContractBindings.tsv)
  }
}
