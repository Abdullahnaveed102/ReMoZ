/*
 * ReMoZ | manifest | StreamedSparseHuffmanContracts
 *
 * Native contracts for the streamed sparse-Huffman production/storage path.
 * - Methods: histogramSummary, artifactBuildConfig, coherentArtifactDescriptor.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native contracts for the streamed sparse-Huffman production/storage path.
  *
  * The four contracts keep the physical streamed and addressed boundaries
  * visible. Internal queues, histogram-summary conversion, tree construction,
  * and store loading are implementation details rather than public graph
  * nodes. Provenance bindings distinguish a canonical histogram from an
  * artifact whose histogram, tree, and prefix-free codebook were built as one
  * coherent transaction.
  */
object StreamedSparseHuffmanContracts {
  val histogramIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.bounded-sparse-symbol-histogram-streamed-block-ram"
  )
  val producerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.sparse-huffman-artifact-producer-streamed"
  )
  val producedStoreIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.sparse-huffman-artifact-produced-store"
  )
  val symbolStreamStoreIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.sparse-huffman-symbol-stream-artifact-store-block-ram-histogram"
  )

  val histogramSummarySchema =
    "modularhwcomp.record.streamed-sparse-symbol-histogram-summary"
  val artifactBuildConfigSchema =
    "modularhwcomp.record.sparse-huffman-artifact-build-config"
  val canonicalHistogramProvenance = "histogram-derived-canonical"
  val coherentHistogramProvenance = "builder-validated-coherent"
  val coherentArtifactProvenance = "builder-validated-cross-stream"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val request = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
  private val response = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.InOrder)
  private val releaseSemantics = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val orderedError = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val mixedError = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.Unordered)
  private val busySemantics = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map {
      case (name, value) => RecordParameterBinding(name, value)
    }
  )

  private def countBits(maxInclusive: Int): Int = {
    require(
      maxInclusive >= 1 && maxInclusive <= Int.MaxValue - 1,
      "counter capacity is outside the safe RTL +1 range"
    )
    Integer.SIZE - Integer.numberOfLeadingZeros(maxInclusive)
  }

  private def indexBits(capacity: Int): Int = {
    require(capacity >= 1, "address capacity must be positive")
    math.max(
      1, Integer.SIZE - Integer.numberOfLeadingZeros(capacity - 1))
  }

  private def maxNodes(maxCodeEntries: Int): Int = {
    require(
      maxCodeEntries >= 2 && maxCodeEntries <= Int.MaxValue / 2,
      "code-entry capacity is outside the safe 2*N-1 range"
    )
    2 * maxCodeEntries - 1
  }

  private def requireRecordWidth(width: BigInt, label: String): Unit =
    require(
      width <= Int.MaxValue,
      s"$label physical record width exceeds the supported Int range"
    )

  private def requireHistogramParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      frameIdBits: Int
  ): Unit = {
    require(
      symbolBits >= 1 && symbolBits <= Int.MaxValue - 1,
      "histogram symbolBits is outside the safe +1 range"
    )
    require(
      maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1,
      "histogram maxFrameSymbols is outside the safe +1 range"
    )
    require(
      maxEntries >= 2 && maxEntries <= maxFrameSymbols,
      "histogram maxEntries must be in 2..maxFrameSymbols"
    )
    require(
      (BigInt(maxEntries) - 1).bitLength <= symbolBits,
      "histogram maxEntries exceeds the unsigned symbol alphabet"
    )
    require(frameIdBits >= 1, "histogram frameIdBits must be positive")
    requireRecordWidth(
      BigInt(symbolBits) + countBits(maxFrameSymbols),
      "histogram BRAM word")
  }

  private def requireArtifactParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int,
      frameIdBits: Int
  ): Int = {
    requireHistogramParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits)
    val nodes = maxNodes(maxCodeEntries)
    require(
      maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1,
      "maxCodeBits is outside the safe +1 range"
    )
    require(metadataBits >= 1, "metadataBits must be positive")
    val cfgWidth =
      BigInt(frameIdBits) +
        countBits(maxFrameSymbols) +
        countBits(maxCodeEntries) +
        symbolBits +
        (BigInt(symbolBits) + 1) +
        countBits(nodes) +
        indexBits(nodes) +
        metadataBits
    val histogramWidth =
      BigInt(indexBits(maxCodeEntries)) + symbolBits +
        countBits(maxFrameSymbols) + 2
    val treeWidth =
      BigInt(indexBits(nodes)) + symbolBits +
        2 * indexBits(nodes) + 3
    val codebookWidth =
      BigInt(indexBits(maxCodeEntries)) + symbolBits + maxCodeBits +
        countBits(maxCodeBits) + 2
    requireRecordWidth(cfgWidth, "artifact config/descriptor")
    requireRecordWidth(histogramWidth, "artifact histogram beat")
    requireRecordWidth(treeWidth, "artifact tree beat")
    requireRecordWidth(codebookWidth, "artifact codebook beat")
    nodes
  }

  private def requireFinalParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int,
      frameIdBits: Int,
      deriveMetadataFromZeroSymbol: Boolean,
      useDenseCounterHistogram: Boolean
  ): Unit = {
    require(
      maxFrameSymbols >= 2,
      "symbol-stream artifact store requires at least two frame symbols")
    requireArtifactParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
      metadataBits, frameIdBits)
    requireRecordWidth(
      BigInt(frameIdBits) + countBits(maxFrameSymbols) + metadataBits,
      "artifact build config")
    require(
      !deriveMetadataFromZeroSymbol ||
        BigInt(maxFrameSymbols).bitLength <= metadataBits,
      "derived zero-symbol count does not fit metadataBits")
    val isPowerOfTwo =
      (maxCodeEntries & (maxCodeEntries - 1)) == 0
    require(
      !useDenseCounterHistogram ||
        (isPowerOfTwo &&
          Integer.numberOfTrailingZeros(maxCodeEntries) == symbolBits),
      "dense histogram requires maxCodeEntries == 2^symbolBits")
  }

  def histogramSummary(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    requireHistogramParameters(
      symbolBits, maxFrameSymbols, maxEntries, frameIdBits)
    record(
      histogramSummarySchema,
      "entry-count-bits" -> countBits(maxEntries).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-entries" -> maxEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "state-num-bits" -> (symbolBits + 1).toString,
      "symbol-bits" -> symbolBits.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString,
      "validation" -> canonicalHistogramProvenance
    )
  }

  def artifactBuildConfig(
      maxFrameSymbols: Int,
      metadataBits: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    require(
      maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1,
      "build-config maxFrameSymbols is outside the safe +1 range")
    require(metadataBits >= 1, "build-config metadataBits must be positive")
    require(frameIdBits >= 1, "build-config frameIdBits must be positive")
    requireRecordWidth(
      BigInt(frameIdBits) + countBits(maxFrameSymbols) + metadataBits,
      "artifact build config")
    record(
      artifactBuildConfigSchema,
      "frame-id-bits" -> frameIdBits.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "metadata-bits" -> metadataBits.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString
    )
  }

  private def histogramBeat(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      validation: String
  ): PayloadType.Record = {
    require(
      Set(canonicalHistogramProvenance, coherentHistogramProvenance)
        .contains(validation),
      s"unsupported streamed histogram provenance '$validation'")
    record(
      SparseHuffmanAddressedStorageContracts.histogramBeatSchema,
      "address-bits" -> indexBits(maxCodeEntries).toString,
      "frequency-bits" -> countBits(maxFrameSymbols).toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "marker-bits" -> "2",
      "symbol-bits" -> symbolBits.toString,
      "validation" -> validation
    )
  }

  private def descriptor(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      metadataBits: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    val config =
      SparseHuffmanAddressedStorageContracts.storeConfig(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits, frameIdBits)
    record(
      SparseHuffmanAddressedStorageContracts.descriptorSchema,
      (config.parameters.map(binding => binding.name -> binding.value) :+
        ("capture-validation" -> coherentArtifactProvenance)): _*
    )
  }

  /** Builder-validated descriptor type exported by the coherent owner store. */
  def coherentArtifactDescriptor(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      metadataBits: Int,
      frameIdBits: Int
  ): PayloadType.Record =
    descriptor(
      symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits, frameIdBits)

  /** Builder-validated histogram type exported by the coherent owner store. */
  def coherentHistogramBeat(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int
  ): PayloadType.Record = {
    requireHistogramParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits = 1)
    histogramBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries,
      coherentHistogramProvenance)
  }

  private def release(frameIdBits: Int): PayloadType.Record = {
    require(frameIdBits >= 1, "release frameIdBits must be positive")
    record(
      SparseHuffmanAddressedStorageContracts.releaseSchema,
      "frame-id-bits" -> frameIdBits.toString,
      "ownership-rule" -> "exact-frame-id")
  }

  private def parameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int,
      extras: (String, String)*
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      (Seq(
        "frame-id-bits" -> frameIdBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "symbol-bits" -> symbolBits.toString
      ) ++ extras): _*
    )

  private def ownedArtifactPorts(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int,
      frameIdBits: Int
  ): Vector[PortContract] = {
    val nodes = maxNodes(maxCodeEntries)
    Vector(
      PortContract(
        "descriptor", PortDirection.Output,
        descriptor(
          symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits,
          frameIdBits),
        frameMetadata,
        "builder-validated coherent owner metadata appears only after the full " +
          "histogram, tree, and prefix-free codebook commit; it remains stable " +
          "until transferred"),
      PortContract(
        "histogram_read", PortDirection.Input,
        SparseHuffmanAddressedStorageContracts.entryReadRequest(
          SparseHuffmanAddressedStorageContracts.entryReadSchema,
          maxCodeEntries, "histogram-entry"),
        request,
        "one in-range request may be outstanding; release.valid blocks admission " +
          "and a silent consumer or owner has no timeout"),
      PortContract(
        "histogram_out", PortDirection.Output,
        histogramBeat(
          symbolBits, maxFrameSymbols, maxCodeEntries,
          coherentHistogramProvenance),
        response,
        "exact coherent stored histogram entry returned in accepted-request " +
          "order with address-derived markers and held stable under backpressure"),
      PortContract(
        "codebook_read", PortDirection.Input,
        SparseHuffmanAddressedStorageContracts.entryReadRequest(
          SparseHuffmanAddressedStorageContracts.entryReadSchema,
          maxCodeEntries, "codebook-entry"),
        request,
        "one in-range request may be outstanding; release.valid blocks admission " +
          "and a silent consumer or owner has no timeout"),
      PortContract(
        "codebook_out", PortDirection.Output,
        SparseHuffmanAddressedStorageContracts.localCodebookBeat(
          symbolBits, maxCodeEntries, maxCodeBits,
          "producer-validated-prefix-free"),
        response,
        "exact builder-produced prefix-free entry returned in accepted-request " +
          "order and held stable under backpressure"),
      PortContract(
        "tree_read", PortDirection.Input,
        SparseHuffmanAddressedStorageContracts.entryReadRequest(
          SparseHuffmanAddressedStorageContracts.nodeReadSchema,
          nodes, "tree-node"),
        request,
        "one in-range request may be outstanding; release.valid blocks admission " +
          "and a silent consumer or owner has no timeout"),
      PortContract(
        "tree_out", PortDirection.Output,
        SparseHuffmanAddressedStorageContracts.localTreeBeat(
          symbolBits, maxCodeEntries,
          SparseHuffmanAddressedStorageContracts.builderValidatedTreeProvenance),
        response,
        "exact deterministic builder tree node returned in accepted-request " +
          "order and held stable under backpressure"),
      PortContract(
        "release", PortDirection.Input, release(frameIdBits),
        releaseSemantics,
        "accepted only after descriptor transfer and after all request, pending, " +
          "and held-response state is idle; exact frameId frees ownership, and " +
          "the caller must not assert release.valid with any read.valid")
    )
  }

  def boundedSparseSymbolHistogramStreamedBlockRam(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireHistogramParameters(
      symbolBits, maxFrameSymbols, maxEntries, frameIdBits)
    ModuleContract(
      identity = histogramIdentity,
      displayName = "BRAM-backed streamed canonical sparse-symbol histogram",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          SparseHistogramContracts.config(maxFrameSymbols, frameIdBits),
          configuration,
          "one nonzero bounded symbolCount and frameId command starts a serial " +
            "maxEntries-row clear; input silence after acceptance has no timeout"),
        PortContract(
          "in", PortDirection.Input,
          MsbHuffmanContracts.entropySymbolFrame(
            symbolBits, maxFrameSymbols),
          frameData,
          "exactly symbolCount ordered marked symbols; each held input may require " +
            "a data-dependent BRAM scan and sorted insertion before the next beat"),
        PortContract(
          "summary", PortDirection.Output,
          histogramSummary(
            symbolBits, maxFrameSymbols, maxEntries, frameIdBits),
          frameMetadata,
          "stable exact canonical summary is published before any entry and " +
            "must transfer before the entry stream begins"),
        PortContract(
          "out", PortDirection.Output,
          histogramBeat(
            symbolBits, maxFrameSymbols, maxEntries,
            canonicalHistogramProvenance),
          frameData,
          "strictly ascending distinct symbols with positive frequencies, exact " +
            "markers, and total frequency equal to symbolCount; stable under stall"),
        PortContract(
          "error", PortDirection.Output, errorPayload, orderedError,
          "registered unbackpressured UnsupportedConfig, ProtocolViolation, or " +
            "CapacityExceeded pulse; partial state is discarded, no summary or " +
            "entry is published, and the next clean cfg recovers"),
        PortContract(
          "busy", PortDirection.Output, busyPayload, busySemantics,
          "high from cfg acceptance through final entry transfer; it reports " +
            "occupancy and does not replace per-port ready")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        symbolBits, maxFrameSymbols, maxEntries, frameIdBits,
        "histogram-storage" -> "explicit-block-ram")
    )
  }

  def sparseHuffmanArtifactProducerStreamed(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireArtifactParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
      metadataBits, frameIdBits)
    val cfgPayload =
      SparseHuffmanAddressedStorageContracts.storeConfig(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits, frameIdBits)
    ModuleContract(
      identity = producerIdentity,
      displayName = "Streamed coherent sparse-Huffman artifact producer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, cfgPayload, configuration,
          "one bounded coherent artifact command; all scalar fields are checked " +
            "before a serial node-array clear, and input silence has no timeout"),
        PortContract(
          "histogram_in", PortDirection.Input,
          histogramBeat(
            symbolBits, maxFrameSymbols, maxCodeEntries,
            canonicalHistogramProvenance),
          frameData,
          "canonical indexed histogram with exact markers, strict symbols, positive " +
            "frequencies, every widened prefix not above symbolCount, and exact final total"),
        PortContract(
          "store_cfg", PortDirection.Output, cfgPayload, configuration,
          "published only after deterministic tree construction and a complete " +
            "depth preflight proves every code fits maxCodeBits; no artifact beat " +
            "can precede this atomic publication boundary"),
        PortContract(
          "histogram_out", PortDirection.Output,
          histogramBeat(
            symbolBits, maxFrameSymbols, maxCodeEntries,
            coherentHistogramProvenance),
          frameData,
          "full coherent histogram replay; phases are strictly sequential and " +
            "tree output cannot begin until its final transfer"),
        PortContract(
          "tree_out", PortDirection.Output,
          SparseHuffmanAddressedStorageContracts.localTreeBeat(
            symbolBits, maxCodeEntries,
            SparseHuffmanAddressedStorageContracts.builderValidatedTreeProvenance),
          frameData,
          "full deterministic stable-frequency/creation-index tree replay after " +
            "the histogram phase; codebook output waits for its final transfer"),
        PortContract(
          "codebook_out", PortDirection.Output,
          SparseHuffmanAddressedStorageContracts.localCodebookBeat(
            symbolBits, maxCodeEntries, maxCodeBits,
            "producer-validated-prefix-free"),
          frameData,
          "complete right-aligned prefix-free codebook emitted by a second leaf " +
            "walk; a one-symbol artifact uses code zero with length one"),
        PortContract(
          "error", PortDirection.Output, errorPayload, orderedError,
          "unbackpressured prepublication fault pulse for malformed cfg/histogram, " +
            "capacity, or depth overflow; no store_cfg or partial artifact is " +
            "published and a clean cfg immediately recovers"),
        PortContract(
          "busy", PortDirection.Output, busyPayload, busySemantics,
          "high throughout clear, load, tree build, depth preflight, and the three " +
            "backpressured publication phases; no phase has a timeout")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits,
        "max-code-bits" -> maxCodeBits.toString,
        "metadata-bits" -> metadataBits.toString)
    )
  }

  def sparseHuffmanArtifactProducedStore(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      useExplicitBlockRam: Boolean = false,
      registerCodebookWrites: Boolean = false
  ): ModuleContract = {
    requireArtifactParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
      metadataBits, frameIdBits)
    val cfgPayload =
      SparseHuffmanAddressedStorageContracts.storeConfig(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits, frameIdBits)
    ModuleContract(
      identity = producedStoreIdentity,
      displayName = "Produced owned addressed sparse-Huffman artifact store",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports =
        Vector(
          PortContract(
            "cfg", PortDirection.Input, cfgPayload, configuration,
            "starts one producer transaction; producer admission is independent " +
              "of retained-store ownership, so one next artifact may prebuild while busy"),
          PortContract(
            "histogram_in", PortDirection.Input,
            histogramBeat(
              symbolBits, maxFrameSymbols, maxCodeEntries,
              canonicalHistogramProvenance),
            frameData,
            "one canonical histogram for the command; malformed input is rejected " +
              "before artifact publication and a silent source has no timeout")
        ) ++
        ownedArtifactPorts(
          symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
          metadataBits, frameIdBits) ++
        Vector(
          PortContract(
            "error", PortDirection.Output, errorPayload, mixedError,
            "producer faults have priority over store faults when simultaneous; " +
              "ordinary prepublication faults recover, but an internal store fault " +
              "after store_cfg publication has no abort feedback and requires reset"),
          PortContract(
            "busy", PortDirection.Output, busyPayload, busySemantics,
            "producer activity or retained-store occupancy; cfg.ready may still be " +
              "high while busy because one subsequent artifact may prebuild")
        ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits,
        "max-code-bits" -> maxCodeBits.toString,
        "metadata-bits" -> metadataBits.toString,
        "register-codebook-writes" -> registerCodebookWrites.toString,
        "use-explicit-block-ram" -> useExplicitBlockRam.toString)
    )
  }

  def sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      useExplicitBlockRam: Boolean = true,
      registerCodebookWrites: Boolean = false,
      deriveMetadataFromZeroSymbol: Boolean = false,
      useDenseCounterHistogram: Boolean = false
  ): ModuleContract = {
    requireFinalParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
      metadataBits, frameIdBits, deriveMetadataFromZeroSymbol,
      useDenseCounterHistogram)
    ModuleContract(
      identity = symbolStreamStoreIdentity,
      displayName =
        "Symbol-stream to owned addressed sparse-Huffman artifact store",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports =
        Vector(
          PortContract(
            "cfg", PortDirection.Input,
            artifactBuildConfig(maxFrameSymbols, metadataBits, frameIdBits),
            configuration,
            if (deriveMetadataFromZeroSymbol)
              "starts one nonempty frame; cfg metadata is ignored and the accepted " +
                "zero-symbol count becomes descriptor metadata"
            else
              "starts one nonempty frame and preserves cfg metadata opaquely into " +
                "the eventual descriptor"),
          PortContract(
            "in", PortDirection.Input,
            MsbHuffmanContracts.entropySymbolFrame(
              symbolBits, maxFrameSymbols),
            frameData,
            "exactly symbolCount marked symbols; histogram work is data-dependent, " +
              "backpressured, and a silent source has no timeout")
        ) ++
        ownedArtifactPorts(
          symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
          metadataBits, frameIdBits) ++
        Vector(
          PortContract(
            "error", PortDirection.Output, errorPayload, mixedError,
            "histogram error has priority if faults coincide; a histogram fault " +
              "before summary publication discards the frame and recovers, while " +
              "an internal store fault after publication requires reset"),
          PortContract(
            "busy", PortDirection.Output, busyPayload, busySemantics,
            "histogram activity, artifact prebuild, or retained ownership; one " +
              "subsequent frame may build behind the retained prior owner, so busy " +
              "is occupancy rather than the inverse of cfg.ready")
        ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits,
        "derive-metadata-from-zero-symbol" ->
          deriveMetadataFromZeroSymbol.toString,
        "max-code-bits" -> maxCodeBits.toString,
        "metadata-bits" -> metadataBits.toString,
        "register-codebook-writes" -> registerCodebookWrites.toString,
        "use-dense-counter-histogram" ->
          useDenseCounterHistogram.toString,
        "use-explicit-block-ram" -> useExplicitBlockRam.toString)
    )
  }
}
