/*
 * ReMoZ | manifest | SparseHuffmanAddressedStorageContracts
 *
 * Native contract for the owned, addressed sparse-Huffman artifact store.
 * - Methods: storeConfig, artifactDescriptor, histogramBeat.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native contract for the owned, addressed sparse-Huffman artifact store.
  *
  * This contract deliberately distinguishes local storage validation from
  * builder-validated Huffman provenance. The RTL checks histogram ordering and
  * totals, codeword shape, and local tree-node shape, but it does not prove that
  * the three streams form one prefix-free, uniquely reachable artifact.
  */
object SparseHuffmanAddressedStorageContracts {
  val storeIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.sparse-huffman-artifact-store-addressed"
  )

  val configSchema =
    "modularhwcomp.record.sparse-huffman-artifact-store-config"
  val descriptorSchema =
    "modularhwcomp.record.sparse-huffman-artifact-descriptor"
  val histogramBeatSchema =
    "modularhwcomp.record.addressed-sparse-symbol-frequency-beat"
  val codebookBeatSchema =
    "modularhwcomp.record.addressed-local-huffman-codebook-entry-beat"
  val treeBeatSchema =
    "modularhwcomp.record.addressed-local-huffman-tree-node-beat"
  val entryReadSchema =
    "modularhwcomp.record.sparse-huffman-entry-read-request"
  val nodeReadSchema =
    "modularhwcomp.record.sparse-huffman-node-read-request"
  val releaseSchema =
    "modularhwcomp.record.sparse-huffman-artifact-release"

  val uncheckedTreeProvenance = "unchecked-load-candidate"
  val localTreeProvenance = "local-shape-checked"
  val builderValidatedTreeProvenance = "builder-validated"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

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
      1,
      Integer.SIZE - Integer.numberOfLeadingZeros(capacity - 1)
    )
  }

  private def maxNodes(maxCodeEntries: Int): Int = {
    require(
      maxCodeEntries >= 2 && maxCodeEntries <= Int.MaxValue / 2,
      "addressed store code-entry capacity is outside the safe 2*N-1 range"
    )
    2 * maxCodeEntries - 1
  }

  private def requireCore(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int
  ): Int = {
    require(
      symbolBits >= 1 && symbolBits <= Int.MaxValue - 1,
      "addressed store symbolBits is outside the safe +1 range"
    )
    countBits(maxFrameSymbols)
    require(
      maxCodeEntries <= maxFrameSymbols,
      "addressed store maxCodeEntries cannot exceed maxFrameSymbols"
    )
    require(
      (BigInt(maxCodeEntries) - 1).bitLength <= symbolBits,
      "addressed store code-entry capacity exceeds the symbol alphabet"
    )
    require(frameIdBits >= 1, "addressed store frameIdBits must be positive")
    maxNodes(maxCodeEntries)
  }

  private def requireCode(
      symbolBits: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): Unit = {
    require(symbolBits >= 1, "addressed codebook symbolBits must be positive")
    maxNodes(maxCodeEntries)
    countBits(maxCodeBits)
  }

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  def storeConfig(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      metadataBits: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    val nodes = requireCore(
      symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits)
    require(metadataBits >= 1, "addressed store metadataBits must be positive")
    record(
      configSchema,
      "entry-count-bits" -> countBits(maxCodeEntries).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "max-nodes" -> nodes.toString,
      "metadata-bits" -> metadataBits.toString,
      "node-count-bits" -> countBits(nodes).toString,
      "node-index-bits" -> indexBits(nodes).toString,
      "state-num-bits" -> (symbolBits + 1).toString,
      "symbol-bits" -> symbolBits.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString
    )
  }

  def artifactDescriptor(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      metadataBits: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    val config = storeConfig(
      symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits, frameIdBits)
    record(
      descriptorSchema,
      (config.parameters.map(binding => binding.name -> binding.value) :+
        ("capture-validation" -> "local-structural-only")): _*
    )
  }

  def histogramBeat(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int,
      validation: String
  ): PayloadType.Record = {
    requireCore(symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits)
    require(
      Set("unchecked-load-candidate", "store-checked").contains(validation),
      s"unsupported addressed histogram provenance '$validation'"
    )
    record(
      histogramBeatSchema,
      "address-bits" -> indexBits(maxCodeEntries).toString,
      "frequency-bits" -> countBits(maxFrameSymbols).toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "marker-bits" -> "2",
      "symbol-bits" -> symbolBits.toString,
      "validation" -> validation
    )
  }

  /**
    * Locally checked codebook beat. This is intentionally incompatible with
    * the prefix-free builder-produced whole-codebook schema.
    */
  def localCodebookBeat(
      symbolBits: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      provenance: String
  ): PayloadType.Record = {
    requireCode(symbolBits, maxCodeEntries, maxCodeBits)
    require(
      Set(
        "unchecked-load-candidate",
        "local-shape-checked",
        "producer-validated-prefix-free"
      ).contains(provenance),
      s"unsupported addressed codebook provenance '$provenance'"
    )
    record(
      codebookBeatSchema,
      "address-bits" -> indexBits(maxCodeEntries).toString,
      "code-bits" -> maxCodeBits.toString,
      "length-bits" -> countBits(maxCodeBits).toString,
      "marker-bits" -> "2",
      "max-code-bits" -> maxCodeBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "provenance" -> provenance,
      "symbol-bits" -> symbolBits.toString
    )
  }

  /**
    * Locally checked creation-order tree beat. Unique-parent reachability and
    * builder provenance remain external preconditions.
    */
  def localTreeBeat(
      symbolBits: Int,
      maxCodeEntries: Int,
      provenance: String
  ): PayloadType.Record = {
    require(symbolBits >= 1, "addressed tree symbolBits must be positive")
    require(
      Set(
        uncheckedTreeProvenance,
        localTreeProvenance,
        builderValidatedTreeProvenance
      ).contains(provenance),
      s"unsupported addressed tree provenance '$provenance'"
    )
    val nodes = maxNodes(maxCodeEntries)
    record(
      treeBeatSchema,
      "address-bits" -> indexBits(nodes).toString,
      "marker-bits" -> "2",
      "max-code-entries" -> maxCodeEntries.toString,
      "max-nodes" -> nodes.toString,
      "node-index-bits" -> indexBits(nodes).toString,
      "provenance" -> provenance,
      "symbol-bits" -> symbolBits.toString
    )
  }

  def entryReadRequest(
      schema: String,
      capacity: Int,
      kind: String
  ): PayloadType.Record = {
    require(
      Set("histogram-entry", "codebook-entry", "tree-node").contains(kind),
      s"unsupported addressed artifact kind '$kind'"
    )
    record(
      schema,
      "address-bits" -> indexBits(capacity).toString,
      "address-kind" -> kind,
      "capacity" -> capacity.toString
    )
  }

  private def release(frameIdBits: Int): PayloadType.Record = {
    require(frameIdBits >= 1, "artifact-release frameIdBits must be positive")
    record(
      releaseSchema,
      "frame-id-bits" -> frameIdBits.toString,
      "ownership-rule" -> "exact-frame-id"
    )
  }

  def addressedStore(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      useBlockRamHint: Boolean = false,
      useExplicitBlockRam: Boolean = false,
      registerCodebookWrites: Boolean = false
  ): ModuleContract = {
    val nodes = requireCore(
      symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits)
    requireCode(symbolBits, maxCodeEntries, maxCodeBits)
    require(metadataBits >= 1, "addressed store metadataBits must be positive")
    require(
      !(useBlockRamHint && useExplicitBlockRam),
      "inferred-memory hint and explicit block RAM are separate candidates"
    )

    val configuration = PortSemantics(
      PortRole.Configuration, TransferProtocol.ReadyValid,
      BoundarySemantics.Configuration, OrderingSemantics.InOrder)
    val frameData = PortSemantics(
      PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Frame, OrderingSemantics.InOrder)
    val descriptor = PortSemantics(
      PortRole.Metadata, TransferProtocol.ReadyValid,
      BoundarySemantics.Frame, OrderingSemantics.InOrder)
    val request = PortSemantics(
      PortRole.Metadata, TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
    val response = PortSemantics(
      PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed, OrderingSemantics.InOrder)
    val releasePort = PortSemantics(
      PortRole.Configuration, TransferProtocol.ReadyValid,
      BoundarySemantics.Configuration, OrderingSemantics.InOrder)
    val mixedError = PortSemantics(
      PortRole.Status, TransferProtocol.ValidPulse,
      BoundarySemantics.Frame, OrderingSemantics.Unordered)

    val histogramIn = histogramBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits,
      "unchecked-load-candidate")
    val histogramOut = histogramBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits,
      "store-checked")
    val codebookIn = localCodebookBeat(
      symbolBits, maxCodeEntries, maxCodeBits, "unchecked-load-candidate")
    val codebookOut = localCodebookBeat(
      symbolBits, maxCodeEntries, maxCodeBits, "local-shape-checked")
    val treeIn = localTreeBeat(
      symbolBits, maxCodeEntries, uncheckedTreeProvenance)
    val treeOut = localTreeBeat(
      symbolBits, maxCodeEntries, localTreeProvenance)

    ModuleContract(
      identity = storeIdentity,
      displayName = "Owned addressed sparse-Huffman artifact store",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          storeConfig(
            symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits,
            frameIdBits),
          configuration,
          "opens one owner; bounded nonzero counts, full-binary node count, " +
            "root-last, bounded stateNum, and entryCount <= symbolCount are " +
            "checked; cross-stream Huffman coherence remains a precondition; " +
            "load streams cannot transfer on the cfg handshake edge"
        ),
        PortContract(
          "histogram_in", PortDirection.Input, histogramIn, frameData,
          "independently stalled indexed prefix; positive frequency, strict " +
            "symbol order, exact markers, and every pre-truncation prefix " +
            "sum <= declared symbolCount are checked"
        ),
        PortContract(
          "codebook_in", PortDirection.Input, codebookIn, frameData,
          "only indices, markers, bounded nonzero length, and right alignment " +
            "are checked; uniqueness, histogram alignment, and prefix-freeness " +
            "are strict producer preconditions"
        ),
        PortContract(
          "tree_in", PortDirection.Input, treeIn, frameData,
          "local node shape, backward distinct children, markers, and final " +
            "leaf cardinality are checked; unique-parent reachability and " +
            "builder provenance are preconditions"
        ),
        PortContract(
          "descriptor", PortDirection.Output,
          artifactDescriptor(
            symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits,
            frameIdBits),
          descriptor,
          "stable owner metadata appears only after all three locally valid " +
            "streams commit; replay remains blocked until descriptor transfer"
        ),
        PortContract(
          "histogram_read", PortDirection.Input,
          entryReadRequest(entryReadSchema, maxCodeEntries, "histogram-entry"),
          request,
          "one in-range request may be outstanding on this independent port; " +
            "a silent responder has no timeout and release.valid blocks admission"
        ),
        PortContract(
          "histogram_out", PortDirection.Output, histogramOut, response,
          "exact stored entry returned in accepted-request order two cycles later " +
            "with address-derived markers, stable under stall"
        ),
        PortContract(
          "codebook_read", PortDirection.Input,
          entryReadRequest(entryReadSchema, maxCodeEntries, "codebook-entry"),
          request,
          "one in-range request may be outstanding on this independent port; " +
            "a silent responder has no timeout and release.valid blocks admission"
        ),
        PortContract(
          "codebook_out", PortDirection.Output, codebookOut, response,
          "exact stored entry returned in accepted-request order two cycles later " +
            "with address-derived markers, stable under stall without upgrading " +
            "its local-only provenance"
        ),
        PortContract(
          "tree_read", PortDirection.Input,
          entryReadRequest(nodeReadSchema, nodes, "tree-node"),
          request,
          "one in-range request may be outstanding on this independent port; " +
            "a silent responder has no timeout and release.valid blocks admission"
        ),
        PortContract(
          "tree_out", PortDirection.Output, treeOut, response,
          "exact stored node returned in accepted-request order two cycles later " +
            "with address-derived markers, stable under stall without upgrading " +
            "its local-only provenance"
        ),
        PortContract(
          "release", PortDirection.Input, release(frameIdBits), releasePort,
          "accepted only after descriptor transfer with every request and " +
            "response port idle; exact frameId frees the store, mismatch retains " +
            "it; owners must not assert release and any read valid together"
        ),
        PortContract(
          "error", PortDirection.Output, errorPayload, mixedError,
          "same-transfer unbackpressured UnsupportedConfig for bad cfg or " +
            "ProtocolViolation for load, read, or release faults; simultaneous " +
            "faults coalesce untagged; load faults abort partial capture, while " +
            "bad reads and release mismatch retain a published artifact"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-code-bits" -> maxCodeBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "metadata-bits" -> metadataBits.toString,
        "register-codebook-writes" -> registerCodebookWrites.toString,
        "symbol-bits" -> symbolBits.toString,
        "use-block-ram-hint" -> useBlockRamHint.toString,
        "use-explicit-block-ram" -> useExplicitBlockRam.toString
      )
    )
  }
}
