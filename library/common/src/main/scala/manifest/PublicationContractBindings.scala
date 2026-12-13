/*
 * ReMoZ | manifest | PublicationContractBindings
 *
 * Incrementally complete executable publication-binding catalog.
 * - Methods: registry, fixedInt32RoundTrip, framedCodeSampleRoundTrip.
 */

package modularhwcomp.manifest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import modularhwcomp.adapters.AlpRdStoredWordCutParameters
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry.{
  PublicationContractBinding,
  PublicationContractRegistry,
  PublicationContractRegistryIssue
}
import modularhwcomp.manifest.schema.{
  BitOrder,
  BoundarySemantics,
  ModuleContract,
  PayloadType
}

/**
  * Explicit publication bindings for the complete block-statistics inventory
  * category.  Each source type is associated with native contract objects at
  * representative supported datatype profiles; this is contract identity and
  * compatibility evidence, not functional or physical qualification.
  */
object BlockStatisticsPublicationBindings {
  private val integerContract = "manifest/ExactBlockBitPackingContracts.scala"
  private val floatingContract = "manifest/FloatingBlockStatisticsContracts.scala"

  private def bind(
      sourceType: String,
      profileId: String,
      implementationSource: String,
      contractSource: String,
      contract: modularhwcomp.manifest.schema.ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract
  )

  val integerProfiles: Vector[(String, ScalarFormat)] = Vector(
    "uint8" -> ScalarFormat.UInt(8),
    "uint16" -> ScalarFormat.UInt(16),
    "uint32" -> ScalarFormat.UInt(32),
    "sint8" -> ScalarFormat.SInt(8),
    "sint16" -> ScalarFormat.SInt(16),
    "sint32" -> ScalarFormat.SInt(32)
  )

  val floatingProfiles: Vector[(String, ScalarFormat)] = Vector(
    "ieee_binary16" -> ScalarFormat.binary16,
    "bfloat16" -> ScalarFormat.BFloat16,
    "ieee_binary32" -> ScalarFormat.binary32
  )

  val bindings: Vector[PublicationContractBinding] =
    integerProfiles.flatMap { case (profile, format) =>
      Vector(
        bind(
          "SequentialBlockMinMax",
          profile,
          "statistics/SequentialBlockMinMax.scala",
          integerContract,
          ExactBlockBitPackingContracts.sequentialBlockMinMax(format, 64)
        ),
        bind(
          "BitWidthDetector",
          profile,
          "statistics/BitWidthDetector.scala",
          integerContract,
          ExactBlockBitPackingContracts.bitWidthDetector(format, 64)
        )
      )
    } ++ floatingProfiles.map { case (profile, format) =>
      bind(
        "FloatingSequentialBlockMinMax",
        profile,
        "statistics/FloatingSequentialBlockMinMax.scala",
        floatingContract,
        FloatingBlockStatisticsContracts.sequentialMinMax(format, 128)
      )
    }

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/**
  * Explicit publication bindings for every public prediction source type.
  *
  * The five binary32 arithmetic services use the exact profiles instantiated
  * by the MGARD/HPEZ graphs. Delta uses the retained 32-bit demonstration
  * profile, while Unit-Delay prediction uses the UInt16 profile instantiated
  * by the CCSDS 121 composition. These rows publish contract and parameter
  * identity only; functional and physical qualification remain separate
  * evidence tiers.
  */
object PredictionPublicationBindings {
  private val prediction = "prediction/"

  private def bind(
      sourceType: String,
      profileId: String,
      usage: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    usage,
    implementationSource,
    contractSource,
    contract
  )

  val bindings: Vector[PublicationContractBinding] = Vector(
    bind(
      "Binary32LinearCombinationRne",
      "ieee_binary32_six_term",
      "connected-codec-internal",
      prediction + "Binary32LinearCombinationRne.scala",
      "manifest/Binary32LinearCombinationContracts.scala",
      Binary32LinearCombinationContracts.service(maxTerms = 6)
    ),
    bind(
      "Binary32RationalLinearCombinationRne",
      "ieee_binary32_six_term_rational",
      "connected-codec-internal",
      prediction + "Binary32RationalLinearCombinationRne.scala",
      "manifest/Binary32RationalLinearCombinationContracts.scala",
      Binary32RationalLinearCombinationContracts.service(maxTerms = 6)
    ),
    bind(
      "Binary32RestrictionPairAddRne",
      "ieee_binary32_mgard_restriction_pair",
      "connected-codec-internal",
      prediction + "Binary32RestrictionPairAddRne.scala",
      "manifest/Binary32RestrictionPairAddContracts.scala",
      Binary32RestrictionPairAddContracts.service
    ),
    bind(
      "Binary32TridiagonalRowApplyRne",
      "ieee_binary32_mgard_tridiagonal_row",
      "connected-codec-internal",
      prediction + "Binary32TridiagonalRowApplyRne.scala",
      "manifest/Binary32TridiagonalRowApplyContracts.scala",
      Binary32TridiagonalRowApplyContracts.service
    ),
    bind(
      "Binary32WeightedInterpolationAddRne",
      "ieee_binary32_mgard_weighted_interpolation",
      "connected-codec-internal",
      prediction + "Binary32WeightedInterpolationAddRne.scala",
      "manifest/Binary32WeightedInterpolationAddContracts.scala",
      Binary32WeightedInterpolationAddContracts.service
    ),
    bind(
      "DeltaEncoder",
      "sint32_delta_varint",
      "connected-codec-internal",
      prediction + "DeltaEncoder.scala",
      "manifest/DeltaVarIntContracts.scala",
      DeltaVarIntContracts.deltaEncoder(sampleBits = 32)
    ),
    bind(
      "DeltaDecoder",
      "sint32_delta_varint",
      "connected-codec-internal",
      prediction + "DeltaDecoder.scala",
      "manifest/DeltaVarIntContracts.scala",
      DeltaVarIntContracts.deltaDecoder(sampleBits = 32)
    ),
    bind(
      "UnitDelayPredictionErrorEncoder",
      "uint16_ccsds121",
      "connected-codec-internal",
      prediction + "UnitDelayPredictionError.scala",
      "manifest/CcsdsPreprocessorContract.scala",
      CcsdsPreprocessorContracts.unitDelayEncoder(ScalarFormat.UInt(16))
    ),
    bind(
      "UnitDelayPredictionErrorDecoder",
      "uint16_ccsds121",
      "connected-codec-internal",
      prediction + "UnitDelayPredictionError.scala",
      "manifest/CcsdsPreprocessorContract.scala",
      CcsdsPreprocessorContracts.unitDelayDecoder(ScalarFormat.UInt(16))
    )
  )

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/**
  * Explicit publication bindings for the complete public block-orchestration
  * inventory category.
  *
  * The scalar scheduler/collector/expander trio is datatype-neutral and is
  * therefore bound for every advertised stored-pattern format. The remaining
  * profiles are the exact MGARD and HPEZ instances exercised by the retained
  * complete codec graphs. These bindings establish contract identity and
  * parameter compatibility; they do not upgrade functional or physical
  * qualification on their own.
  */
object BlockOrchestrationPublicationBindings {
  private val blocking = "blocking/"

  private def bind(
      sourceType: String,
      profileId: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract
  )

  val scalarProfiles: Vector[(String, ScalarFormat)] =
    SourceDriftPublicationBindings.scalarFormats.collect {
      case (profile, format, "advertised-codec-boundary") => profile -> format
    }

  private val canonicalBlockBindings = scalarProfiles.flatMap {
    case (profile, format) =>
      Vector(
        bind(
          "BlockScheduler",
          profile,
          blocking + "BlockScheduler.scala",
          "manifest/StructuralContracts.scala",
          BlockOrchestrationContracts.scheduler(format, 64)
        ),
        bind(
          "BlockCollector",
          profile,
          blocking + "BlockCollector.scala",
          "manifest/StructuralContracts.scala",
          BlockOrchestrationContracts.collector(format, 64)
        ),
        bind(
          "BlockExpander",
          profile,
          blocking + "BlockExpander.scala",
          "manifest/StructuralContracts.scala",
          BlockOrchestrationContracts.expander(format, 64)
        )
      )
  }

  private val selectedCodecBindings = Vector(
    bind(
      "AddressedStencilContextGatherer",
      "ieee_binary32_hpez_16x16",
      blocking + "AddressedStencilContextGatherer.scala",
      "manifest/AddressedStencilContextGathererContracts.scala",
      AddressedStencilContextGathererContracts.gatherer(
        ScalarFormat.binary32,
        scheduleLength = 255,
        addressSpaceSize = 256,
        levelCount = 5,
        maxOperands = 6,
        kernelTagBits = 4
      )
    ),
    bind(
      "FramedStaticPermutation",
      "ieee_binary32_mgard_shuffle64",
      blocking + "FramedStaticPermutation.scala",
      "manifest/FramedStaticPermutationContracts.scala",
      FramedStaticPermutationContracts.mgardShuffle64
    ),
    bind(
      "FramedStaticPermutation",
      "ieee_binary32_mgard_unshuffle64",
      blocking + "FramedStaticPermutation.scala",
      "manifest/FramedStaticPermutationContracts.scala",
      FramedStaticPermutationContracts.mgardUnshuffle64
    ),
    bind(
      "StaticIndexLevelScheduler",
      "mgard_1d_64",
      blocking + "StaticIndexLevelScheduler.scala",
      "manifest/StaticIndexLevelSchedulerContracts.scala",
      StaticIndexLevelSchedulerContracts.scheduler(
        itemCount = 64,
        levelCount = 7,
        scheduleBinding = "mgard-1.6.0-1d-64"
      )
    ),
    bind(
      "StaticStencilScheduler",
      "hpez_fp32_16x16",
      blocking + "StaticStencilScheduler.scala",
      "manifest/StaticStencilSchedulerContracts.scala",
      StaticStencilSchedulerContracts.scheduler(
        scheduleLength = 255,
        addressSpaceSize = 256,
        levelCount = 5,
        maxOperands = 6,
        kernelTagBits = 4,
        scheduleBinding = "hpez-2.0-q2-fp32-16x16"
      )
    )
  )

  val bindings: Vector[PublicationContractBinding] =
    canonicalBlockBindings ++ selectedCodecBindings

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}
/**
  * Explicit publication bindings for the complete public infrastructure
  * inventory category.
  *
  * The representative capacities match retained characterization emitters.
  * Storage and frame guards that merely preserve scalar bit patterns are
  * bound for every advertised boundary format; this does not imply numeric
  * interpretation or physical qualification of every profile.
  */
object InfrastructurePublicationBindings {
  private val infrastructure = "infrastructure/"
  private val storageContract = "manifest/StorageContracts.scala"
  private val structuralContract = "manifest/StructuralContracts.scala"
  private val lz4Contract = "manifest/Lz4StoredBitContracts.scala"
  private val snappyContract = "manifest/SnappyStoredBitContracts.scala"

  val scalarProfiles: Vector[(String, ScalarFormat)] =
    SourceDriftPublicationBindings.scalarFormats.collect {
      case (profile, format, "advertised-codec-boundary") => profile -> format
    }

  private def bind(
      sourceType: String,
      profileId: String,
      usage: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    usage,
    implementationSource,
    contractSource,
    contract
  )

  private val addressedByteStore = bind(
    "AddressedByteStore",
    "opaque_byte8",
    "standalone-service",
    infrastructure + "AddressedByteStore.scala",
    storageContract,
    StorageContracts.addressedByteStore(4096, useBlockRam = true)
  )

  private val prefetchedAddressedByteStore = bind(
    "PrefetchedAddressedByteStore",
    "opaque_byte8",
    "connected-codec-internal",
    infrastructure + "PrefetchedAddressedByteStore.scala",
    storageContract,
    StorageContracts.prefetchedAddressedByteStore(
      4144,
      useBlockRam = true,
      enableSequentialPrefetch = true
    )
  )

  private val elasticBuffer = bind(
    "ElasticBuffer",
    "stored_pattern_256",
    "standalone-service",
    infrastructure + "ElasticBuffer.scala",
    structuralContract,
    ElasticBufferContracts.buffer(
      PayloadType.Bits(256, BitOrder.LeastSignificantFirst),
      BoundarySemantics.Beat,
      entries = 2,
      isolateReady = true
    )
  )

  private val explicitBlockRam = scalarProfiles.map { case (profile, format) =>
    bind(
      "ExplicitBlockRam1R1WModule",
      profile,
      "standalone-service",
      infrastructure + "ExplicitBlockRam1R1W.scala",
      storageContract,
      StorageContracts.explicitBlockRam1R1W(4096, format)
    )
  }

  private val framePassThrough = bind(
    "FramePassThrough",
    "byte_stream_4",
    "standalone-service",
    infrastructure + "FramePassThrough.scala",
    structuralContract,
    FramePassThroughContracts.passThrough(busBytes = 4, moduleId = 1)
  )

  private val framedSampleGuards = scalarProfiles.map { case (profile, format) =>
    bind(
      "FramedSampleGuard",
      profile,
      "connected-codec-internal",
      infrastructure + "FramedSampleGuard.scala",
      lz4Contract,
      Lz4StoredBitContracts.sampleGuard(format, lanes = 1)
    )
  }

  private val storedBitControllers = scalarProfiles.map { case (profile, format) =>
    bind(
      "StoredBitCodecRoundTripController",
      profile,
      "connected-codec-internal",
      infrastructure + "StoredBitCodecRoundTripController.scala",
      snappyContract,
      SnappyStoredBitContracts.controller(
        format,
        maxFrameBytes = 4096,
        minimumEncodedBytes = 25,
        expectedInverseBlockCount = 1,
        inverseBlockCountMatchesCompressor = false
      )
    )
  }

  private val synchronousByteStore = bind(
    "SynchronousByteStore",
    "opaque_byte8",
    "standalone-service",
    infrastructure + "SynchronousByteStore.scala",
    storageContract,
    StorageContracts.synchronousByteStore(
      maxBytes = 8192,
      tagBits = 2,
      responseDepth = 3
    )
  )

  private val synchronousScalarFifos = scalarProfiles.map { case (profile, format) =>
    bind(
      "SynchronousScalarFifo",
      profile,
      "standalone-service",
      infrastructure + "SynchronousScalarFifo.scala",
      storageContract,
      StorageContracts.synchronousScalarFifo(
        format,
        boundary = BoundarySemantics.Beat,
        entries = 4096,
        responseDepth = 3,
        useExplicitBlockRam = true
      )
    )
  }

  /** Infrastructure rows present before the R17 shared-reader addition. */
  val preR17Bindings: Vector[PublicationContractBinding] =
    Vector(addressedByteStore, elasticBuffer, framePassThrough,
      synchronousByteStore) ++
      explicitBlockRam ++ framedSampleGuards ++ storedBitControllers ++
      synchronousScalarFifos

  /** Additive R17 rows kept separate so dated catalogs remain immutable. */
  val r17Bindings: Vector[PublicationContractBinding] =
    Vector(prefetchedAddressedByteStore)

  val bindings: Vector[PublicationContractBinding] =
    preR17Bindings ++ r17Bindings

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/** Executable publication bindings for the closed semantic-storage services. */
object SemanticFrameStoragePublicationBindings {
  private val storage = "storage/"

  private def bind(
      sourceType: String,
      profileId: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract
  )

  private val floatingProfiles: Vector[(String, ScalarFormat)] = Vector(
    "ieee_binary16" -> ScalarFormat.binary16,
    "bfloat16" -> ScalarFormat.BFloat16,
    "ieee_binary32" -> ScalarFormat.binary32
  )

  private val fixedBindings: Vector[PublicationContractBinding] = Vector(
    bind("DenseSideFrameWriter", "dense_side_16x32_b64", storage + "DenseSideFrameStorage.scala",
      "manifest/DenseSideFrameStorageContracts.scala", DenseSideFrameStorageContracts.frameWriter(16, 32, 64, 64)),
    bind("DenseSideFrameReader", "dense_side_16x32_b64", storage + "DenseSideFrameStorage.scala",
      "manifest/DenseSideFrameStorageContracts.scala", DenseSideFrameStorageContracts.frameReader(16, 32, 64, 64)),
    bind("DenseSideFrameReaderAddressed", "dense_side_addressed_7x16_b64", storage + "DenseSideFrameReaderAddressed.scala",
      "manifest/DenseSideFrameStorageContracts.scala", DenseSideFrameStorageContracts.frameReaderAddressed(7, 16, 64, 64, metadataBits = 39, sideSentinel = Some(0), useExplicitBlockRam = true)),
    bind("DenseSideFrameStoreAddressed", "dense_side_addressed_7x16_b4096", storage + "DenseSideFrameStoreAddressed.scala",
      "manifest/DenseSideFrameStorageContracts.scala", DenseSideFrameStorageContracts.frameStoreAddressed(7, 16, 4096, 4096, metadataBits = 39, sideSentinel = Some(0), useExplicitBlockRam = true)),
    bind("FramedAddressedScratchpad", "ieee_binary32_b256", storage + "FramedAddressedScratchpad.scala",
      "manifest/FramedAddressedScratchpadContracts.scala", FramedAddressedScratchpadContracts.scratchpadBlockRam(ScalarFormat.binary32, 256)),
    bind("MappedBlockArtifactStoreAddressed", "uint16_b64", storage + "MappedBlockArtifactStoreAddressed.scala",
      "manifest/CcsdsMappedBlockReplayContracts.scala", CcsdsMappedBlockReplayContracts.store(ScalarFormat.UInt(16), 63, 13, 16)),
    bind("RawBlockArtifactStoreAddressed", "ieee_binary32_b64", storage + "RawBlockArtifactStoreAddressed.scala",
      "manifest/RawBlockArtifactStoreContracts.scala", RawBlockArtifactStoreContracts.store(ScalarFormat.binary32, 64)),
    bind("SparseHuffmanArtifactStoreAddressed", "sparse_huffman_4096x128", storage + "SparseHuffmanArtifactStoreAddressed.scala",
      "manifest/SparseHuffmanAddressedStorageContracts.scala", SparseHuffmanAddressedStorageContracts.addressedStore(7, 4096, 128, 127, metadataBits = 32, frameIdBits = 16, useExplicitBlockRam = true))
  )

  private val floatingArtifactPairs = floatingProfiles.flatMap {
    case (profile, format) =>
      Vector(
        bind(
          "FloatingDomainBlockArtifactStoreAddressed",
          s"${profile}_b64_side16",
          storage + "FloatingDomainBlockArtifactStoreAddressed.scala",
          "manifest/FloatingDomainBlockArtifactContracts.scala",
          FloatingDomainBlockArtifactContracts.store(
            format,
            maxBlockSize = 64,
            maxSideItems = 16,
            useExplicitBlockRam = true
          )
        ),
        bind(
          "FloatingDomainBlockReplayAddressed",
          s"${profile}_b64_side16",
          "adapters/FloatingDomainBlockReplayAddressed.scala",
          "manifest/FloatingDomainBlockArtifactContracts.scala",
          FloatingDomainBlockArtifactContracts.replay(
            format,
            maxBlockSize = 64,
            maxSideItems = 16
          )
        )
      )
  }

  val bindings: Vector[PublicationContractBinding] =
    fixedBindings ++ floatingArtifactPairs

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/**
  * Explicit publication bindings for the complete public
  * quantization/arithmetic inventory category.
  *
  * These are concrete profiles already represented by the reusable hardware:
  * binary32/binary64 arithmetic services, bounded integer block quantizers,
  * the CCSDS boundary map, and checked reconstruction/proof services.  A row
  * establishes source-to-contract identity only; functional and routed
  * qualification remain independent evidence tiers.  Binary32DivRne reuses
  * its pre-existing source-drift binding so the global catalog has one
  * canonical source/profile key.
  */
object QuantizationArithmeticPublicationBindings {
  private val quantization = "quantization/"

  private def bind(
      sourceType: String,
      profileId: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract
  )

  private val existingBinary32Divider =
    SourceDriftPublicationBindings.bindings.find(
      row => row.sourceType == "Binary32DivRne" &&
        row.profileId == "ieee_binary32"
    ).getOrElse(throw new IllegalStateException(
      "missing canonical Binary32DivRne source-drift binding"))

  val bindings: Vector[PublicationContractBinding] = Vector(
    bind(
      "BankedBlockStepDequantizer", "uint32_b64_l8_rounded_minimum",
      quantization + "BankedBlockStepDequantizer.scala",
      "manifest/BoundedLossyQuantizationContracts.scala",
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        ScalarFormat.UInt(32), 64, 8)),
    bind(
      "Binary32AddSubRne", "ieee_binary32",
      quantization + "Binary32AddSubRne.scala",
      "manifest/Binary32AddSubRneContracts.scala",
      Binary32AddSubRneContracts.service),
    bind(
      "Binary32AddSubRneIterative", "ieee_binary32_iterative",
      quantization + "Binary32AddSubRneIterative.scala",
      "manifest/Binary32AddSubRneContracts.scala",
      Binary32AddSubRneIterativeContracts.service),
    bind(
      "Binary32Binary64AbsoluteErrorChecker", "binary32_binary64_bound",
      quantization + "Binary32Binary64AbsoluteErrorChecker.scala",
      "manifest/MixedPrecisionQuantizationContracts.scala",
      Binary32Binary64AbsoluteErrorCheckerContracts.service),
    existingBinary32Divider,
    bind(
      "Binary32ExactAbsoluteErrorChecker", "ieee_binary32_exact_bound",
      quantization + "Binary32ExactAbsoluteErrorChecker.scala",
      "manifest/Binary32ExactAbsoluteErrorCheckerContracts.scala",
      Binary32ExactAbsoluteErrorCheckerContracts.checker),
    bind(
      "Binary32LinearDequantizerRne", "ieee_binary32_sint64",
      quantization + "Binary32LinearQuantization.scala",
      "manifest/Binary32LinearQuantizationContracts.scala",
      Binary32LinearQuantizationContracts.dequantizer),
    bind(
      "Binary32LinearQuantizerRna", "ieee_binary32_sint64",
      quantization + "Binary32LinearQuantization.scala",
      "manifest/Binary32LinearQuantizationContracts.scala",
      Binary32LinearQuantizationContracts.quantizer),
    bind(
      "Binary32MulRne", "ieee_binary32",
      quantization + "Binary32MulRne.scala",
      "manifest/Binary32MulRneContracts.scala",
      Binary32MulRneContracts.service),
    bind(
      "Binary32MulRneIterative", "ieee_binary32_iterative",
      quantization + "Binary32MulRneIterative.scala",
      "manifest/Binary32MulRneContracts.scala",
      Binary32MulRneIterativeContracts.service),
    bind(
      "Binary32NonnegativeFloor", "ieee_binary32_uint17",
      quantization + "Binary32NonnegativeFloor.scala",
      "manifest/Binary32NonnegativeFloorContracts.scala",
      Binary32NonnegativeFloorContracts.service(outputBits = 17)),
    bind(
      "Binary32OddLatticeRadiusDeriver", "ieee_binary32_binary64_radius",
      quantization + "Binary32OddLatticeRadiusDeriver.scala",
      "manifest/Binary32OddLatticeRadiusDeriverContracts.scala",
      Binary32OddLatticeRadiusDeriverContracts.deriver),
    bind(
      "Binary32SignedCoefficientScaleAddRne", "binary32_sint32_binary64",
      quantization + "Binary32SignedCoefficientScaleAddRne.scala",
      "manifest/MixedPrecisionQuantizationContracts.scala",
      Binary32SignedCoefficientScaleAddContracts.service),
    bind(
      "Binary32TridiagonalSolveRne", "ieee_binary32_order64",
      quantization + "Binary32TridiagonalSolveRne.scala",
      "manifest/Binary32TridiagonalSolveContracts.scala",
      Binary32TridiagonalSolveContracts.service(maxOrder = 64)),
    bind(
      "Binary64AddSubRneIterative", "ieee_binary64_iterative",
      quantization + "Binary64AddSubRneIterative.scala",
      "manifest/Binary64ArithmeticContracts.scala",
      Binary64ArithmeticContracts.addSubtract),
    bind(
      "Binary64DivRne", "ieee_binary64",
      quantization + "Binary64DivRne.scala",
      "manifest/Binary64ArithmeticContracts.scala",
      Binary64ArithmeticContracts.divide),
    bind(
      "Binary64MulRne", "ieee_binary64",
      quantization + "Binary64MulRne.scala",
      "manifest/Binary64ArithmeticContracts.scala",
      Binary64ArithmeticContracts.multiply),
    bind(
      "Binary64SymmetricLiftingUpdate", "ieee_binary64_symmetric_lifting",
      quantization + "Binary64SymmetricLiftingUpdate.scala",
      "manifest/Binary64SymmetricLiftingUpdateContracts.scala",
      Binary64SymmetricLiftingUpdateContracts.service),
    bind(
      "CcsdsPredictionErrorMapper", "uint16_ccsds121",
      quantization + "CcsdsPredictionErrorMapper.scala",
      "manifest/CcsdsPreprocessorContract.scala",
      CcsdsPreprocessorContracts.boundaryMapper(ScalarFormat.UInt(16))),
    bind(
      "CcsdsPredictionErrorUnmapper", "uint16_ccsds121",
      quantization + "CcsdsPredictionErrorMapper.scala",
      "manifest/CcsdsPreprocessorContract.scala",
      CcsdsPreprocessorContracts.boundaryUnmapper(ScalarFormat.UInt(16))),
    bind(
      "EarlyTerminatingCheckedUnsignedProductToSigned64",
      "sint64_uint64_early_terminating",
      quantization + "EarlyTerminatingCheckedUnsignedProductToSigned64.scala",
      "manifest/EarlyTerminatingCheckedUnsignedProductToSigned64Contracts.scala",
      EarlyTerminatingCheckedUnsignedProductToSigned64Contracts.reconstructor),
    bind(
      "FramedBinary32LinearDequantizerRne", "ieee_binary32_sint64_frame64",
      quantization + "FramedBinary32LinearQuantization.scala",
      "manifest/FramedBinary32LinearQuantizationContracts.scala",
      FramedBinary32LinearQuantizationContracts.dequantizer(itemCount = 64)),
    bind(
      "FramedBinary32LinearQuantizerRna", "ieee_binary32_sint64_frame64",
      quantization + "FramedBinary32LinearQuantization.scala",
      "manifest/FramedBinary32LinearQuantizationContracts.scala",
      FramedBinary32LinearQuantizationContracts.quantizer(itemCount = 64)),
    bind(
      "IterativeAsymmetricUnsignedDivider", "uint64_uint32_q1",
      quantization + "IterativeUnsignedDivider.scala",
      "manifest/IntegerArithmeticContracts.scala",
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(
        dividendBits = 64, divisorBits = 32, quotientBitsPerCycle = 1)),
    bind(
      "IterativeCheckedOddLatticeQuantizer", "binary32_binary64_sint64",
      quantization + "IterativeCheckedOddLatticeQuantizer.scala",
      "manifest/IterativeCheckedOddLatticeQuantizerContracts.scala",
      IterativeCheckedOddLatticeQuantizerContracts.quantizer),
    bind(
      "IterativeCheckedUnsignedProductToSigned64", "sint64_uint64_fixed64",
      quantization + "IterativeCheckedUnsignedProductToSigned64.scala",
      "manifest/IterativeCheckedUnsignedProductToSigned64Contracts.scala",
      IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor),
    bind(
      "IterativeUnsignedDivider", "uint32",
      quantization + "IterativeUnsignedDivider.scala",
      "manifest/IntegerArithmeticContracts.scala",
      IntegerArithmeticContracts.iterativeUnsignedDivider(width = 32)),
    bind(
      "ParallelIterativeBlockStepQuantizer", "uint32_b64_l8_rounded_minimum",
      quantization + "ParallelIterativeBlockStepQuantizer.scala",
      "manifest/BoundedLossyQuantizationContracts.scala",
      BoundedLossyQuantizationContracts.parallelIterativeBlockStepQuantizer(
        ScalarFormat.UInt(32), 64, 8)),
    bind(
      "PipelinedUnsignedMultiplier32", "uint32_product",
      quantization + "PipelinedUnsignedMultiplier32.scala",
      "manifest/BoundedLossyQuantizationContracts.scala",
      BoundedLossyQuantizationContracts.pipelinedUnsignedMultiplier32()),
    bind(
      "ZeroAnchorBlockDequantizer", "uint16_b64_l8_absolute_error",
      quantization + "ZeroAnchorBlockCodec.scala",
      "manifest/BoundedLossyQuantizationContracts.scala",
      BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(
        ScalarFormat.UInt(16), 64, 8)),
    bind(
      "ZeroAnchorBlockQuantizer", "uint16_b64_l8_absolute_error",
      quantization + "ZeroAnchorBlockCodec.scala",
      "manifest/BoundedLossyQuantizationContracts.scala",
      BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(
        ScalarFormat.UInt(16), 64, 8))
  )

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/**
  * Exact publication bindings for the selected-codec adapter boundary slice.
  *
  * Each source type is bound at the production profile that caused it to enter
  * the paper-facing scope.  Exact representation pairs retain inverse and graph
  * semantics; numeric conversions that round or restrict their input domain
  * remain deliberately one-way and are not advertised as reciprocal codecs.
  */
object SelectedAdapterPublicationBindings {
  private val adapters = "adapters/"

  private def bind(
      sourceType: String,
      profileId: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract
  )

  private val binary32Cut = AlpRdStoredWordCutParameters.binary32
  private val denseSidePayload = DenseSideContracts.atomPayload(
    denseBits = 7,
    sideBits = 16
  )

  val bindings: Vector[PublicationContractBinding] = Vector(
    bind(
      "Binary32ToSignedInt64Rna", "ieee_binary32_to_sint64_rna",
      adapters + "Binary32SignedInt64Conversions.scala",
      "manifest/Binary32SignedInt64ConversionContracts.scala",
      Binary32SignedInt64ConversionContracts.toSigned),
    bind(
      "SignedInt64ToBinary32Rne", "sint64_to_ieee_binary32_rne",
      adapters + "Binary32SignedInt64Conversions.scala",
      "manifest/Binary32SignedInt64ConversionContracts.scala",
      Binary32SignedInt64ConversionContracts.fromSigned),
    bind(
      "Binary64FiniteToBinary32Rne", "ieee_binary64_to_binary32_rne",
      adapters + "Binary64FiniteToBinary32.scala",
      "manifest/Binary64FiniteToBinary32Contracts.scala",
      Binary64FiniteToBinary32Contracts.service),
    bind(
      "Binary64ToSignedInt64Rne", "ieee_binary64_to_sint64_rne",
      adapters + "Binary64NearestEvenIntegerConversions.scala",
      "manifest/Binary64NearestEvenIntegerConversionContracts.scala",
      Binary64NearestEvenIntegerConversionContracts.toSigned),
    bind(
      "UnsignedInt64ToBinary64Rne", "uint64_to_ieee_binary64_rne",
      adapters + "Binary64NearestEvenIntegerConversions.scala",
      "manifest/Binary64NearestEvenIntegerConversionContracts.scala",
      Binary64NearestEvenIntegerConversionContracts.fromUnsigned),
    bind(
      "BoundedStoredWordCutSplitter", "ieee_binary32_cut16_31",
      adapters + "BoundedStoredWordCut.scala",
      "manifest/BoundedStoredWordCutContracts.scala",
      BoundedStoredWordCutContracts.splitter(
        ScalarFormat.binary32, binary32Cut)),
    bind(
      "BoundedStoredWordCutJoiner", "ieee_binary32_cut16_31",
      adapters + "BoundedStoredWordCut.scala",
      "manifest/BoundedStoredWordCutContracts.scala",
      BoundedStoredWordCutContracts.joiner(
        ScalarFormat.binary32, binary32Cut)),
    bind(
      "LsbWordToByteStream", "lsb64_storage_words",
      adapters + "LsbWordByteAdapters.scala",
      "manifest/LsbWordByteContracts.scala",
      LsbWordByteContracts.wordToByte),
    bind(
      "ByteStreamToLsbWord", "lsb64_storage_words",
      adapters + "LsbWordByteAdapters.scala",
      "manifest/LsbWordByteContracts.scala",
      LsbWordByteContracts.byteToWord),
    bind(
      "DecoupledFork2", "dense7_side16_frame",
      adapters + "DecoupledFork2.scala",
      "manifest/StructuralContracts.scala",
      DecoupledFork2Contracts.fork(
        denseSidePayload,
        boundary = BoundarySemantics.Frame)),
    bind(
      "FixedInt32LittleEndianSerializer", "int32_le_items4096",
      adapters + "FixedInt32LittleEndian.scala",
      "manifest/FixedInt32TransportContracts.scala",
      FixedInt32TransportContracts.serializer(maxItems = 4096)),
    bind(
      "FixedInt32LittleEndianParser", "int32_le_items4096",
      adapters + "FixedInt32LittleEndian.scala",
      "manifest/FixedInt32TransportContracts.scala",
      FixedInt32TransportContracts.parser(maxItems = 4096)),
    bind(
      "FramedCodeToSampleAdapter", "ieee_binary32_framed_code_sample",
      adapters + "FramedCodeSampleAdapter.scala",
      "manifest/FramedCodeSampleAdapterContracts.scala",
      FramedCodeSampleAdapterContracts.codeToSample(ScalarFormat.binary32)),
    bind(
      "FramedSampleToCodeAdapter", "ieee_binary32_framed_code_sample",
      adapters + "FramedCodeSampleAdapter.scala",
      "manifest/FramedCodeSampleAdapterContracts.scala",
      FramedCodeSampleAdapterContracts.sampleToCode(ScalarFormat.binary32)),
    bind(
      "PositiveUInt32ToBinary64", "positive_uint32_binary64",
      adapters + "PositiveUInt32Binary64.scala",
      "manifest/PositiveUInt32Binary64Contracts.scala",
      PositiveUInt32Binary64Contracts.uint32ToBinary64),
    bind(
      "PositiveBinary64ToUInt32", "positive_uint32_binary64",
      adapters + "PositiveUInt32Binary64.scala",
      "manifest/PositiveUInt32Binary64Contracts.scala",
      PositiveUInt32Binary64Contracts.binary64ToUInt32)
  )

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/** Direct reciprocal graphs for exact selected-codec adapter boundaries. */
object SelectedAdapterInstanceGraphs {
  val fixedInt32RoundTripIdentity =
    modularhwcomp.manifest.schema.ModuleIdentity.requireValid(
      "modularhwcomp.composition.fixed-int32-little-endian-round-trip")
  val framedCodeSampleRoundTripIdentity =
    modularhwcomp.manifest.schema.ModuleIdentity.requireValid(
      "modularhwcomp.composition.framed-code-sample-round-trip")

  private def entry(
      key: String,
      contract: ModuleContract
  ): modularhwcomp.manifest.registry.ModuleInstanceEntry =
    modularhwcomp.manifest.registry.ModuleInstanceEntry(
      modularhwcomp.manifest.registry.ModuleInstanceIdentity
        .requireForContract(key, contract),
      contract)

  def fixedInt32RoundTrip(
      maxItems: Int = 4096,
      frameIdBits: Int = 16
  ) = {
    val serializer = entry(
      "serializer",
      FixedInt32TransportContracts.serializer(maxItems, frameIdBits))
    val parser = entry(
      "parser",
      FixedInt32TransportContracts.parser(maxItems, frameIdBits))
    modularhwcomp.manifest.registry.ModuleInstanceGraph.build(
      fixedInt32RoundTripIdentity,
      Vector(serializer, parser),
      Vector(modularhwcomp.manifest.registry.ModuleInstanceEdge(
        serializer.identity, "out", parser.identity, "in")))
  }

  def framedCodeSampleRoundTrip(
      format: ScalarFormat = ScalarFormat.binary32
  ) = {
    val toSample = entry(
      "code-to-sample",
      FramedCodeSampleAdapterContracts.codeToSample(format))
    val toCode = entry(
      "sample-to-code",
      FramedCodeSampleAdapterContracts.sampleToCode(format))
    modularhwcomp.manifest.registry.ModuleInstanceGraph.build(
      framedCodeSampleRoundTripIdentity,
      Vector(toSample, toCode),
      Vector(modularhwcomp.manifest.registry.ModuleInstanceEdge(
        toSample.identity, "out", toCode.identity, "in")))
  }
}

/**
  * Explicit publication bindings for the reversible, bounded coding slice.
  *
  * This slice deliberately contains complete transform/inverse families whose
  * framing, padding, ordering, and datatype semantics are already native and
  * unambiguous: dense/side records, minimum-offset block coding, fixed MSB
  * fields, position bitmaps, bounded dictionaries, and stored-zero bitmaps.
  * Stateful Huffman and Rice artifact orchestration remains outside this slice
  * until its phase ownership is published with the same precision.
  */
object ReversibleCodingPublicationBindings {
  private val coding = "coding/"

  private def bind(
      sourceType: String,
      profileId: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract
  )

  private val dictionaryParameters =
    modularhwcomp.coding.SmallDictionaryCodecParameters(
      keyWidth = 16, maximumEntries = 8)

  val bindings: Vector[PublicationContractBinding] = Vector(
    bind(
      "DenseSideSplitter", "dense7_side16",
      coding + "DenseSideSplitter.scala",
      "manifest/DenseSideContracts.scala",
      DenseSideContracts.splitter(denseBits = 7, sideBits = 16)),
    bind(
      "DenseSideJoiner", "dense7_side16",
      coding + "DenseSideJoiner.scala",
      "manifest/DenseSideContracts.scala",
      DenseSideContracts.joiner(denseBits = 7, sideBits = 16)),
    bind(
      "BlockOffsetEncoder", "uint16_b64_exact_minimum",
      coding + "BlockOffsetEncoder.scala",
      "manifest/ExactBlockBitPackingContracts.scala",
      ExactBlockBitPackingContracts.blockOffsetEncoder(
        ScalarFormat.UInt(16), maxBlockSize = 64)),
    bind(
      "BlockOffsetDecoder", "uint16_b64_exact_minimum",
      coding + "BlockOffsetDecoder.scala",
      "manifest/ExactBlockBitPackingContracts.scala",
      ExactBlockBitPackingContracts.blockOffsetDecoder(
        ScalarFormat.UInt(16), maxBlockSize = 64)),
    bind(
      "SerialFixedWidthBlockPacker", "uint16_b64_exact_minimum",
      coding + "SerialFixedWidthBlockPacker.scala",
      "manifest/ExactBlockBitPackingContracts.scala",
      ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(
        ScalarFormat.UInt(16), maxBlockSize = 64)),
    bind(
      "SerialFixedWidthBlockUnpacker", "uint16_b64_exact_minimum",
      coding + "SerialFixedWidthBlockUnpacker.scala",
      "manifest/ExactBlockBitPackingContracts.scala",
      ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        ScalarFormat.UInt(16), maxBlockSize = 64)),
    bind(
      "MsbFixedFieldPacker", "field2_frame64",
      coding + "MsbFixedFieldCodec.scala",
      "manifest/MsbFixedFieldContracts.scala",
      MsbFixedFieldContracts.packer(fieldWidth = 2, maxFields = 64)),
    bind(
      "MsbFixedFieldParser", "field2_frame64",
      coding + "MsbFixedFieldCodec.scala",
      "manifest/MsbFixedFieldContracts.scala",
      MsbFixedFieldContracts.parser(fieldWidth = 2, maxFields = 64)),
    bind(
      "PositionFlagBitmapPacker", "positions64",
      coding + "PositionFlagBitmapCodec.scala",
      "manifest/PositionFlagBitmapContracts.scala",
      PositionFlagBitmapContracts.packer(maxPositions = 64)),
    bind(
      "PositionFlagBitmapParser", "positions64",
      coding + "PositionFlagBitmapCodec.scala",
      "manifest/PositionFlagBitmapContracts.scala",
      PositionFlagBitmapContracts.parser(maxPositions = 64)),
    bind(
      "SmallDictionaryEncoder", "key16_entries8",
      coding + "SmallDictionaryCodec.scala",
      "manifest/SmallDictionaryCodecContracts.scala",
      SmallDictionaryCodecContracts.encoder(dictionaryParameters)),
    bind(
      "SmallDictionaryDecoder", "key16_entries8",
      coding + "SmallDictionaryCodec.scala",
      "manifest/SmallDictionaryCodecContracts.scala",
      SmallDictionaryCodecContracts.decoder(dictionaryParameters)),
    bind(
      "ZeroBitmapCompactor", "ieee_binary32_b64",
      coding + "ZeroBitmapCodec.scala",
      "manifest/ZeroBitmapContracts.scala",
      ZeroBitmapContracts.compactor(
        ScalarFormat.binary32, maxBlockSize = 64)),
    bind(
      "ZeroBitmapSplitter", "ieee_binary32_b64",
      coding + "ZeroBitmapCodec.scala",
      "manifest/ZeroBitmapContracts.scala",
      ZeroBitmapContracts.splitter(
        ScalarFormat.binary32, maxBlockSize = 64)),
    bind(
      "ZeroBitmapJoiner", "ieee_binary32_b64",
      coding + "ZeroBitmapCodec.scala",
      "manifest/ZeroBitmapContracts.scala",
      ZeroBitmapContracts.joiner(
        ScalarFormat.binary32, maxBlockSize = 64))
  )

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/**
  * Explicit publication bindings for the reciprocal Rice field slice.
  *
  * The split/join pair preserves mapped residuals exactly, while the unary
  * and fixed-remainder pairs preserve their separately typed Rice fields.
  * Keeping all six rows at one production-sized UInt16 profile prevents the
  * quotient, remainder, mapped-value, and generic entropy-bit boundaries from
  * being mistaken for interchangeable UInt streams.
  */
object RiceCodingPublicationBindings {
  private val coding = "coding/"
  private val format = ScalarFormat.UInt(16)
  private val maxCodes = 63
  private val maxK = 13
  private val frameIdBits = 16

  private def bind(
      sourceType: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    "uint16_codes63_k13",
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract
  )

  val bindings: Vector[PublicationContractBinding] = Vector(
    bind(
      "RiceUnaryQuotientEncoder",
      coding + "RiceUnaryQuotientCodec.scala",
      "manifest/CcsdsRiceFieldContracts.scala",
      CcsdsRiceFieldContracts.unaryEncoder(
        format, maxCodes, maxK, frameIdBits)),
    bind(
      "RiceUnaryQuotientDecoder",
      coding + "RiceUnaryQuotientCodec.scala",
      "manifest/CcsdsRiceFieldContracts.scala",
      CcsdsRiceFieldContracts.unaryDecoder(
        format, maxCodes, maxK, frameIdBits)),
    bind(
      "RiceFixedRemainderEncoder",
      coding + "RiceFixedRemainderCodec.scala",
      "manifest/CcsdsRiceFieldContracts.scala",
      CcsdsRiceFieldContracts.remainderEncoder(
        format, maxCodes, maxK, frameIdBits)),
    bind(
      "RiceFixedRemainderDecoder",
      coding + "RiceFixedRemainderCodec.scala",
      "manifest/CcsdsRiceFieldContracts.scala",
      CcsdsRiceFieldContracts.remainderDecoder(
        format, maxCodes, maxK, frameIdBits)),
    bind(
      "RiceMappedValueSplitter",
      coding + "RiceMappedValueSplitJoin.scala",
      "manifest/CcsdsRiceSplitJoinContracts.scala",
      CcsdsRiceSplitJoinContracts.splitter(
        format, maxCodes, maxK, frameIdBits)),
    bind(
      "RiceMappedValueJoiner",
      coding + "RiceMappedValueSplitJoin.scala",
      "manifest/CcsdsRiceSplitJoinContracts.scala",
      CcsdsRiceSplitJoinContracts.joiner(
        format, maxCodes, maxK, frameIdBits))
  )

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/**
  * Exact completion of the connected SInt32 Delta-VarInt data path.
  *
  * DeltaEncoder/DeltaDecoder are already part of the public prediction slice.
  * These six rows publish the remaining reciprocal ZigZag, ULEB128, and byte
  * width-conversion stages at the exact code width and bus width used by the
  * native eight-node round-trip graph.  The ULEB format identity is preserved
  * through the packer/unpacker so generic byte lanes cannot be connected as if
  * their stream grammars were interchangeable.
  */
object DeltaVarIntCompletionPublicationBindings {
  private val adapters = "adapters/"
  private val coding = "coding/"
  private val codeBits = 33
  private val busBytes = 4
  private val profileId = "sint32_code33_bus4"
  private val formatIdentity = Some(
    DeltaVarIntContracts.uleb128FormatIdentity(codeBits))

  private def bind(
      sourceType: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract
  )

  val bindings: Vector[PublicationContractBinding] = Vector(
    bind(
      "ZigZagEncoder",
      coding + "ZigZagEncoder.scala",
      "manifest/DeltaVarIntContracts.scala",
      DeltaVarIntContracts.zigZagEncoder(codeBits)),
    bind(
      "ZigZagDecoder",
      coding + "ZigZagDecoder.scala",
      "manifest/DeltaVarIntContracts.scala",
      DeltaVarIntContracts.zigZagDecoder(codeBits)),
    bind(
      "Uleb128Encoder",
      coding + "Uleb128Encoder.scala",
      "manifest/DeltaVarIntContracts.scala",
      DeltaVarIntContracts.uleb128Encoder(codeBits)),
    bind(
      "Uleb128Decoder",
      coding + "Uleb128Decoder.scala",
      "manifest/DeltaVarIntContracts.scala",
      DeltaVarIntContracts.uleb128Decoder(codeBits)),
    bind(
      "BytePacker",
      adapters + "BytePacker.scala",
      "manifest/BytePackingContracts.scala",
      BytePackingContracts.packer(busBytes, formatIdentity)),
    bind(
      "ByteUnpacker",
      adapters + "ByteUnpacker.scala",
      "manifest/BytePackingContracts.scala",
      BytePackingContracts.unpacker(busBytes, formatIdentity))
  )

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/**
  * Explicit publication bindings for the connected sparse-Huffman owner path.
  *
  * These rows use the exact PEH1 production profile and correspond to the
  * generic children in the connected family parent: streamed histogram and
  * coherent artifact construction, retained addressed storage, three
  * serialized artifact clients and reciprocal entropy-byte packing. The
  * family-path compact tree serializer remains visible in the connected graph
  * but is not counted as a public reusable source type. Ownership completion
  * and release are specified by the parent contract and are not inferred from
  * any isolated child row.
  */
object HuffmanOwnedPathPublicationBindings {
  private val coding = "coding/"
  private val symbolBits = 7
  private val maxFrameSymbols = 4096
  private val maxCodeEntries = 128
  private val maxCodeBits = 127
  private val metadataBits = 32
  private val frameIdBits = 16

  private def bind(
      sourceType: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    "peh1_symbol7_frame4096_entries128_bits127",
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract
  )

  val bindings: Vector[PublicationContractBinding] = Vector(
    bind(
      "BoundedSparseSymbolHistogramStreamedBlockRam",
      coding + "BoundedSparseSymbolHistogramStreamedBlockRam.scala",
      "manifest/StreamedSparseHuffmanContracts.scala",
      StreamedSparseHuffmanContracts
        .boundedSparseSymbolHistogramStreamedBlockRam(
          symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits)),
    bind(
      "SparseHuffmanArtifactProducerStreamed",
      coding + "SparseHuffmanArtifactProducerStreamed.scala",
      "manifest/StreamedSparseHuffmanContracts.scala",
      StreamedSparseHuffmanContracts.sparseHuffmanArtifactProducerStreamed(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits)),
    bind(
      "SparseHuffmanArtifactProducedStore",
      coding + "SparseHuffmanArtifactProducerStreamed.scala",
      "manifest/StreamedSparseHuffmanContracts.scala",
      StreamedSparseHuffmanContracts.sparseHuffmanArtifactProducedStore(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits,
        useExplicitBlockRam = true,
        registerCodebookWrites = false)),
    bind(
      "SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram",
      coding + "BoundedSparseSymbolHistogramStreamedBlockRam.scala",
      "manifest/StreamedSparseHuffmanContracts.scala",
      StreamedSparseHuffmanContracts
        .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
          symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
          metadataBits, frameIdBits,
          useExplicitBlockRam = true,
          registerCodebookWrites = false,
          deriveMetadataFromZeroSymbol = false,
          useDenseCounterHistogram = false)),
    bind(
      "SparseHuffmanEntropyBitCountAddressed",
      coding + "SparseHuffmanEntropyBitCountAddressed.scala",
      "manifest/SparseHuffmanAddressedEntropyContracts.scala",
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits)),
    bind(
      "SparseHuffmanTreePreorderAddressed",
      coding + "SparseHuffmanArtifactConsumers.scala",
      "manifest/SparseHuffmanAddressedTreeTraversalContracts.scala",
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits,
        frameIdBits, validateTraversal = false)),
    bind(
      "SparseHuffmanPrefixEncoderReadClient",
      coding + "SparseHuffmanArtifactConsumers.scala",
      "manifest/SparseHuffmanAddressedPrefixContracts.scala",
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits, validateCodebook = false)),
    bind(
      "SparseHuffmanArtifactPhaseScheduler",
      coding + "SparseHuffmanArtifactPhaseScheduler.scala",
      "manifest/SparseHuffmanArtifactPhaseSchedulerContracts.scala",
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits,
        validateTreeTraversal = false,
        validateCodebook = false)),
    bind(
      "MsbEntropyBitToByte",
      coding + "MsbEntropyByteAdapters.scala",
      "manifest/MsbHuffmanContracts.scala",
      MsbHuffmanContracts.msbEntropyBitToByte(
        maxFrameSymbols * maxCodeBits, frameIdBits)),
    bind(
      "MsbByteToEntropyBit",
      coding + "MsbEntropyByteAdapters.scala",
      "manifest/MsbHuffmanContracts.scala",
      MsbHuffmanContracts.msbByteToEntropyBit(
        maxFrameSymbols * maxCodeBits, frameIdBits))
  )

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/**
  * Exact publication bindings for the remaining selected-codec coding and
  * entropy source types. The profiles below are not synthetic examples: they
  * are the retained UInt16 BOH/SZ3, PEH1, HPEZ FP32-Q2, and zfp instances that
  * caused each generic implementation to enter the paper-facing inventory.
  */
object CodingEntropyCompletionPublicationBindings {
  private val coding = "coding/"
  private val frameIdBits = 16

  private def bind(
      sourceType: String,
      profileId: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType,
    profileId,
    "connected-codec-internal",
    implementationSource,
    contractSource,
    contract)

  private val bohSymbolBits = 16
  private val bohFrameSymbols = 4096
  private val bohCodeEntries = 128
  private val bohCodeBits = 32
  private val bohMaxBits = bohFrameSymbols * bohCodeBits
  private val bohMaxNodes = 2 * bohCodeEntries - 1
  private val bohMaxBytes = (bohMaxBits + 7) / 8

  private val pehSymbolBits = 7
  private val pehFrameSymbols = 4096
  private val pehCodeEntries = 128
  private val pehCodeBits = 127

  private val hpezSymbolBits = 16
  private val hpezFrameSymbols = 256
  private val hpezCodeEntries = 256
  private val hpezCodeBits = 16
  private val hpezMetadataBits = 265

  val bindings: Vector[PublicationContractBinding] = Vector(
    bind(
      "BlockDeltaZigZagEncoder", "uint16_b64",
      coding + "BlockDeltaZigZagCodec.scala",
      "manifest/BlockDeltaZigZagContracts.scala",
      BlockDeltaZigZagContracts.encoder(ScalarFormat.UInt(16), 64)),
    bind(
      "BlockDeltaZigZagDecoder", "uint16_b64",
      coding + "BlockDeltaZigZagCodec.scala",
      "manifest/BlockDeltaZigZagContracts.scala",
      BlockDeltaZigZagContracts.decoder(ScalarFormat.UInt(16), 64)),
    bind(
      "BoundedSparseHistogramRecordValidator", "boh_uint16_4096x128",
      coding + "BoundedSparseHistogramRecordValidator.scala",
      "manifest/SparseHuffmanArtifactContracts.scala",
      SparseHuffmanArtifactContracts.histogramRecordValidator(
        bohSymbolBits, bohFrameSymbols, bohCodeEntries, frameIdBits)),
    bind(
      "BoundedSparseHuffmanTreeBuilderIterative", "boh_uint16_4096x128",
      coding + "BoundedSparseHuffmanTreeBuilderIterative.scala",
      "manifest/SparseHuffmanArtifactContracts.scala",
      SparseHuffmanArtifactContracts.iterativeTreeBuilder(
        bohSymbolBits, bohFrameSymbols, bohCodeEntries, frameIdBits,
        validateInput = true)),
    bind(
      "HuffmanTreeToCodebookParentTable", "boh_uint16_4096x128_bits32",
      coding + "HuffmanTreeToCodebookParentTable.scala",
      "manifest/SparseHuffmanArtifactContracts.scala",
      SparseHuffmanArtifactContracts.parentTableCodebook(
        bohSymbolBits, bohFrameSymbols, bohCodeEntries, bohCodeBits,
        frameIdBits, validateInput = true)),
    bind(
      "BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated",
      "boh_uint16_4096x128_bits32",
      coding + "BoundedSparseHuffmanTreeBuilderIterative.scala",
      "manifest/SparseHuffmanArtifactContracts.scala",
      SparseHuffmanArtifactContracts.validatedArtifactBuilder(
        bohSymbolBits, bohFrameSymbols, bohCodeEntries, bohCodeBits,
        frameIdBits, useParentTableConverter = true,
        trustCanonicalHistogram = false)),
    bind(
      "BoundedSparseSymbolHistogramIterative", "boh_uint16_4096x128",
      coding + "BoundedSparseSymbolHistogramIterative.scala",
      "manifest/SparseHistogramContracts.scala",
      SparseHistogramContracts.iterative(
        bohSymbolBits, bohFrameSymbols, bohCodeEntries, frameIdBits)),
    bind(
      "BoundedSparseSymbolHistogramPipelined", "sz3_uint16_4096x128",
      coding + "BoundedSparseSymbolHistogramPipelined.scala",
      "manifest/SparseHistogramContracts.scala",
      SparseHistogramContracts.pipelined(
        bohSymbolBits, bohFrameSymbols, bohCodeEntries, frameIdBits,
        useOneHotMatchCommit = false)),
    bind(
      "SparseHuffmanEntropyBitCount", "boh_uint16_4096x128_bits32",
      coding + "SparseHuffmanEntropyBitCount.scala",
      "manifest/SparseEntropyCostContracts.scala",
      SparseEntropyCostContracts.weightedBitCount(
        bohSymbolBits, bohFrameSymbols, bohCodeEntries, bohCodeBits,
        frameIdBits)),
    bind(
      "HuffmanPrefixEncoder", "sz3_uint16_4096x128_bits32",
      coding + "HuffmanPrefixCodec.scala",
      "manifest/MsbHuffmanContracts.scala",
      MsbHuffmanContracts.huffmanPrefixEncoder(
        bohSymbolBits, bohFrameSymbols, bohCodeEntries, bohCodeBits,
        frameIdBits, validateCodebook = true)),
    bind(
      "HuffmanPrefixDecoder", "sz3_uint16_4096x128_bits32",
      coding + "HuffmanPrefixCodec.scala",
      "manifest/MsbHuffmanContracts.scala",
      MsbHuffmanContracts.huffmanPrefixDecoder(
        bohSymbolBits, bohFrameSymbols, bohCodeEntries, bohCodeBits,
        frameIdBits)),
    bind(
      "FramedMsbEntropyBitToByte", "sz3_bits131072",
      coding + "FramedMsbEntropyBitToByte.scala",
      "manifest/MsbHuffmanContracts.scala",
      MsbHuffmanContracts.framedMsbEntropyBitToByte(
        bohMaxBits, frameIdBits)),
    bind(
      "HuffmanTreeMsbByteDecoder", "boh_uint16_4096x255_bytes16384",
      coding + "HuffmanTreeMsbByteDecoder.scala",
      "manifest/MsbHuffmanContracts.scala",
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
        bohSymbolBits, bohFrameSymbols, bohMaxNodes, bohMaxBytes,
        frameIdBits)),
    bind(
      "HuffmanPrefixEncoderAddressed", "peh1_symbol7_frame4096_entries128_bits127",
      coding + "HuffmanPrefixEncoderAddressed.scala",
      "manifest/MsbHuffmanContracts.scala",
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(
        pehSymbolBits, pehFrameSymbols, pehCodeEntries, pehCodeBits,
        frameIdBits, validateCodebook = false)),
    bind(
      "HuffmanPrefixEncoderSparseLookup", "hpez_q2_symbol16_frame256",
      coding + "HuffmanPrefixEncoderSparseLookup.scala",
      "manifest/MsbHuffmanContracts.scala",
      MsbHuffmanContracts.huffmanPrefixEncoderSparseLookup(
        hpezSymbolBits, hpezFrameSymbols, hpezCodeEntries, hpezCodeBits,
        frameIdBits, validateCodebook = false)),
    bind(
      "HuffmanPrefixDecoderSparseLookup", "hpez_q2_symbol16_frame256",
      coding + "HuffmanPrefixDecoderSparseLookup.scala",
      "manifest/MsbHuffmanContracts.scala",
      MsbHuffmanContracts.huffmanPrefixDecoderSparseLookup(
        hpezSymbolBits, hpezFrameSymbols, hpezCodeEntries, hpezCodeBits,
        frameIdBits, validateCodebook = false)),
    bind(
      "DenseSideAddressedSymbolReplay", "hpez_q2_symbol16_frame256",
      coding + "DenseSideAddressedSymbolReplay.scala",
      "manifest/DenseSideAddressedSymbolReplayContracts.scala",
      DenseSideAddressedSymbolReplayContracts.replay(
        hpezSymbolBits, 32, hpezFrameSymbols, 256, frameIdBits,
        metadataBits = 256, sideSentinel = Some(0))),
    bind(
      "SentinelEntropySymbolToDenseSideBeat", "hpez_q2_symbol16_frame256",
      coding + "SentinelEntropySymbolToDenseSideBeat.scala",
      "manifest/SentinelEntropySymbolToDenseSideBeatContracts.scala",
      SentinelEntropySymbolToDenseSideBeatContracts.adapter(
        hpezSymbolBits, hpezFrameSymbols, sideSentinel = 0)),
    bind(
      "SparseHuffmanPrefixEncoderSparseLookupReadClient",
      "hpez_q2_symbol16_frame256",
      coding + "SparseHuffmanPrefixEncoderSparseLookupReadClient.scala",
      "manifest/SparseWideHuffmanArtifactContracts.scala",
      SparseWideHuffmanArtifactContracts.prefixEncoderReadClient(
        hpezSymbolBits, hpezFrameSymbols, hpezCodeEntries, hpezCodeBits,
        hpezMetadataBits, frameIdBits, validateCodebook = false)),
    bind(
      "SparseWideHuffmanArtifactPhaseScheduler",
      "hpez_q2_symbol16_frame256",
      coding + "SparseWideHuffmanArtifactPhaseScheduler.scala",
      "manifest/SparseWideHuffmanArtifactContracts.scala",
      SparseWideHuffmanArtifactContracts.scheduler(
        hpezSymbolBits, hpezFrameSymbols, hpezCodeEntries, hpezCodeBits,
        hpezMetadataBits, frameIdBits,
        validateTreeTraversal = false,
        validateCodebook = false,
        trustCoherentProducer = true)),
    bind(
      "LsbBitReservoirWriter", "peh_lsb7_word8",
      coding + "LsbBitReservoirWriter.scala",
      "manifest/LsbReservoirContracts.scala",
      LsbReservoirContracts.writer(maxFieldBits = 7, wordBits = 8)),
    bind(
      "LsbBitReservoirWriter", "zfp_lsb64_word64",
      coding + "LsbBitReservoirWriter.scala",
      "manifest/LsbReservoirContracts.scala",
      LsbReservoirContracts.writer(maxFieldBits = 136, wordBits = 64)),
    bind(
      "LsbBitReservoirReader", "peh_lsb7_word8",
      coding + "LsbBitReservoirReader.scala",
      "manifest/LsbReservoirContracts.scala",
      LsbReservoirContracts.reader(maxReadBits = 7, wordBits = 8)),
    bind(
      "LsbBitReservoirReader", "zfp_lsb64_word64",
      coding + "LsbBitReservoirReader.scala",
      "manifest/LsbReservoirContracts.scala",
      LsbReservoirContracts.reader(maxReadBits = 64, wordBits = 64))
  )

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}

/** Incrementally complete executable publication-binding catalog. */
object PublicationContractBindings {
  /** Exact live-catalog predecessor used by the dated September releases. */
  val preR17Bindings: Vector[PublicationContractBinding] =
    SourceDriftPublicationBindings.bindings.filterNot(
      _.sourceType == "Binary32DivRne") ++
      BlockStatisticsPublicationBindings.bindings ++
      PredictionPublicationBindings.bindings ++
      BlockOrchestrationPublicationBindings.bindings ++
      InfrastructurePublicationBindings.preR17Bindings ++
      SemanticFrameStoragePublicationBindings.bindings ++
      QuantizationArithmeticPublicationBindings.bindings ++
      SelectedAdapterPublicationBindings.bindings ++
      ReversibleCodingPublicationBindings.bindings ++
      RiceCodingPublicationBindings.bindings ++
      DeltaVarIntCompletionPublicationBindings.bindings ++
      HuffmanOwnedPathPublicationBindings.bindings ++
      CodingEntropyCompletionPublicationBindings.bindings

  /** Current additive rows introduced after the Step-4 frozen catalog. */
  val r17Bindings: Vector[PublicationContractBinding] =
    InfrastructurePublicationBindings.r17Bindings

  val bindings: Vector[PublicationContractBinding] =
    preR17Bindings ++ r17Bindings

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)

  val tsvHeader: Vector[String] = SourceDriftPublicationBindings.tsvHeader

  def tsv: String = {
    val rows = bindings.sortBy(row => (row.sourceType, row.profileId)).map { row =>
      Vector(
        row.sourceType,
        row.profileId,
        row.usage,
        row.implementationSource,
        row.contractSource,
        row.contract.identity.value,
        row.contract.category.id,
        row.contract.interfaceProfile.id,
        row.parameterSet.value
      ).mkString("\t")
    }
    (tsvHeader.mkString("\t") +: rows).mkString("\n") + "\n"
  }
}

/** Rebuild only the canonical workspace publication-binding table. */
object EmitPublicationContractBindings extends App {
  require(args.isEmpty, "this exporter does not accept output arguments")
  val start = Paths.get("").toAbsolutePath.normalize
  val root = Iterator.iterate(start)(_.getParent).takeWhile(_ != null)
    .find(path => Files.isDirectory(path.resolve("evaluation/config")))
    .getOrElse(throw new IllegalStateException("cannot locate workspace evaluation/config"))
  val output = root.resolve("evaluation/config/publication_contract_bindings.tsv")
  require(!Files.isSymbolicLink(output), "refusing symbolic-link binding table")
  Files.write(output, PublicationContractBindings.tsv.getBytes(StandardCharsets.UTF_8))
}
