/*
 * ReMoZ | manifest | SparseWideHuffmanArtifactContracts
 *
 * Native contracts for active-row wide-symbol Huffman artifact consumers.
 * - Methods: prefixEncoderReadClient, scheduler, checkedSharedStore.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Native contracts for active-row wide-symbol Huffman artifact consumers. */
object SparseWideHuffmanArtifactContracts {
  val prefixClientIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.sparse-wide-huffman-prefix-encoder-read-client")
  val schedulerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.control.sparse-wide-huffman-artifact-phase-scheduler")

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")
  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val readRequest = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
  private val readResponse = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameCommand = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val framePulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def requireParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int,
      frameIdBits: Int): Unit = {
    require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
    require(maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1)
    require(
      maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSymbols &&
        maxCodeEntries <= Int.MaxValue / 2)
    require((BigInt(maxCodeEntries) - 1).bitLength <= symbolBits)
    require(maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1)
    require(
      BigInt(maxFrameSymbols) * BigInt(maxCodeBits) <= Int.MaxValue)
    require(
      BigInt(symbolBits) + BigInt(maxCodeBits).bitLength +
        BigInt(maxCodeBits) <= Int.MaxValue)
    require(metadataBits >= 1)
    require(frameIdBits >= 1)
  }

  private def input(contract: ModuleContract, name: String): PayloadType =
    contract.inputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no input named $name")).payload

  private def output(contract: ModuleContract, name: String): PayloadType =
    contract.outputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no output named $name")).payload

  def prefixEncoderReadClient(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = false): ModuleContract = {
    requireParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
      metadataBits, frameIdBits)
    val maxBits = MsbHuffmanContracts.encodedBitCapacity(
      maxFrameSymbols, maxCodeBits)
    val provenance = if (validateCodebook) "local-shape-checked"
      else SparseHuffmanAddressedPrefixContracts.trustedCodebookProvenance

    ModuleContract(
      identity = prefixClientIdentity,
      displayName = "Sparse wide-Huffman prefix encoder read client",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "descriptor", PortDirection.Input,
          SparseHuffmanAddressedStorageContracts.artifactDescriptor(
            symbolBits, maxFrameSymbols, maxCodeEntries,
            metadataBits, frameIdBits),
          frameMetadata,
          "one owner descriptor with bounded nonzero counts, full-binary node " +
            "count, and root-last structure; unused metadata remains opaque"),
        PortContract(
          "codebook_in", PortDirection.Input,
          SparseHuffmanAddressedStorageContracts.localCodebookBeat(
            symbolBits, maxCodeEntries, maxCodeBits, provenance),
          readResponse,
          if (validateCodebook)
            "one exact marked response per request; duplicate symbols, code " +
              "shape, and prefix-freeness are checked during active-row load"
          else
            "one exact marked response per request from a producer-validated " +
              "prefix-free source; duplicate symbols and code shape are checked"),
        PortContract(
          "in", PortDirection.Input,
          MsbHuffmanContracts.entropySymbolFrame(
            symbolBits, maxFrameSymbols),
          frameData,
          "exactly descriptor.symbolCount framed symbols; every symbol must " +
            "match one of the retained active rows"),
        PortContract(
          "codebook_read", PortDirection.Output,
          SparseHuffmanAddressedStorageContracts.entryReadRequest(
            SparseHuffmanAddressedStorageContracts.entryReadSchema,
            maxCodeEntries, "codebook-entry"),
          readRequest,
          "stable sequential addresses zero through entryCount-1 with at most " +
            "one outstanding synchronous-store request"),
        PortContract(
          "out", PortDirection.Output,
          MsbHuffmanContracts.entropyBitFrame(maxBits),
          frameData,
          "exact right-aligned codewords emitted most-significant bit first; " +
            "each input symbol uses a bounded sequential active-row scan"),
        PortContract(
          "error", PortDirection.Output, errorPayload, framePulse,
          "one registered unsupported-config or protocol-violation pulse; an " +
            "accepted peer response is drained before recovery"),
        PortContract(
          "busy", PortDirection.Output, busyPayload, frameStatus,
          "high from descriptor acceptance through final-bit retirement or " +
            "pending-response drain; this client never releases the store")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxCodeBits),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "lookup" -> "sequential-active-entry-scan",
        "max-code-bits" -> maxCodeBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "metadata-bits" -> metadataBits.toString,
        "storage" -> "active-entry-bram",
        "symbol-bits" -> symbolBits.toString,
        "validate-codebook" -> validateCodebook.toString))
  }

  def scheduler(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      validateTreeTraversal: Boolean = false,
      validateCodebook: Boolean = false,
      trustCoherentProducer: Boolean = false): ModuleContract = {
    requireParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
      metadataBits, frameIdBits)
    val counter =
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits)
    val traversal =
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits,
        frameIdBits, validateTreeTraversal)
    val prefix = prefixEncoderReadClient(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
      metadataBits, frameIdBits, validateCodebook)
    val coherentStore =
      StreamedSparseHuffmanContracts
        .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
          symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
          metadataBits, frameIdBits)
    val descriptorPayload =
      if (trustCoherentProducer) output(coherentStore, "descriptor")
      else input(counter, "descriptor")
    val histogramPayload =
      if (trustCoherentProducer) output(coherentStore, "histogram_out")
      else input(counter, "histogram_in")
    val codebookPayload =
      if (trustCoherentProducer) output(coherentStore, "codebook_out")
      else input(prefix, "codebook_in")
    val treePayload =
      if (trustCoherentProducer) output(coherentStore, "tree_out")
      else input(traversal, "tree_in")

    ModuleContract(
      identity = schedulerIdentity,
      displayName = "Shared sparse wide-Huffman artifact phase scheduler",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "descriptor", PortDirection.Input, descriptorPayload,
          frameMetadata,
          if (trustCoherentProducer)
            "one builder-validated coherent owner descriptor is delivered to " +
              "the three serialized clients"
          else
            "one locally validated owner descriptor is delivered to the three " +
              "serialized clients"),
        PortContract(
          "histogram_read", PortDirection.Output,
          output(counter, "histogram_read"), readRequest,
          "entropy-phase histogram request"),
        PortContract(
          "histogram_in", PortDirection.Input,
          histogramPayload, readResponse,
          if (trustCoherentProducer)
            "builder-coherent entropy-phase response including pending-error drain"
          else
            "locally store-checked entropy-phase response including pending-error drain"),
        PortContract(
          "codebook_read", PortDirection.Output,
          output(prefix, "codebook_read"), readRequest,
          "one physical port time-shared by entropy and prefix phases"),
        PortContract(
          "codebook_in", PortDirection.Input,
          codebookPayload, readResponse,
          if (trustCoherentProducer)
            "builder-produced prefix-free codebook replay"
          else if (validateCodebook) "runtime prefix-validated codebook replay"
          else "producer-validated prefix-free codebook replay"),
        PortContract(
          "tree_read", PortDirection.Output,
          output(traversal, "tree_read"), readRequest,
          "tree-phase creation-order request"),
        PortContract(
          "tree_in", PortDirection.Input,
          treePayload, readResponse,
          if (trustCoherentProducer)
            "deterministic builder-produced connected tree replay"
          else if (validateTreeTraversal) "runtime unique-reachability-validated tree replay"
          else "deterministic-builder-validated tree replay"),
        PortContract(
          "entropy", PortDirection.Output, output(counter, "out"), frameData,
          "one exact weighted bit count retires before the reuse decision"),
        PortContract(
          "reuse", PortDirection.Input,
          SparseHuffmanArtifactPhaseSchedulerContracts.reuseCommand(frameIdBits),
          frameCommand,
          "matching frame id selects analysis-only completion or tree plus prefix"),
        PortContract(
          "tree", PortDirection.Output, output(traversal, "out"), frameData,
          "complete preorder retires before prefix codebook loading begins"),
        PortContract(
          "symbols", PortDirection.Input, input(prefix, "in"), frameData,
          "descriptor-sized source replay for the wide active-row encoder"),
        PortContract(
          "bits", PortDirection.Output, output(prefix, "out"), frameData,
          "exact MSB-first prefix payload"),
        PortContract(
          "complete", PortDirection.Output,
          SparseHuffmanArtifactPhaseSchedulerContracts.completion(frameIdBits),
          framePulse,
          "one frame-id pulse after analysis-only reuse or final-bit acceptance"),
        PortContract(
          "error", PortDirection.Output, errorPayload, framePulse,
          "one error and no completion after all accepted peer obligations drain"),
        PortContract(
          "busy", PortDirection.Output, busyPayload, frameStatus,
          "high through completion or peer drain; scheduler never releases storage")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "lookup" -> "sequential-active-entry-scan",
        "max-code-bits" -> maxCodeBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "metadata-bits" -> metadataBits.toString,
        "symbol-bits" -> symbolBits.toString,
        "trust-coherent-producer" -> trustCoherentProducer.toString,
        "validate-codebook" -> validateCodebook.toString,
        "validate-tree-traversal" -> validateTreeTraversal.toString))
  }
}

/** Checked composition of one generic store and the wide phase scheduler. */
object SparseWideHuffmanArtifactInstanceGraphs {
  val checkedSharedStoreIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.graph.sparse-wide-huffman-checked-shared-artifact-schedule")

  private def entry(
      key: String,
      contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def checkedSharedStore(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      useBlockRamHint: Boolean = false,
      useExplicitBlockRam: Boolean = false,
      registerCodebookWrites: Boolean = false,
      validateTreeTraversal: Boolean = true,
      validateCodebook: Boolean = true
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    require(
      validateTreeTraversal && validateCodebook,
      "generic local-shape store graph requires both runtime validators")
    val store = entry(
      "artifact-store",
      SparseHuffmanAddressedStorageContracts.addressedStore(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits, useBlockRamHint, useExplicitBlockRam,
        registerCodebookWrites))
    val scheduler = entry(
      "wide-artifact-scheduler",
      SparseWideHuffmanArtifactContracts.scheduler(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits, validateTreeTraversal, validateCodebook))

    ModuleInstanceGraph.build(
      checkedSharedStoreIdentity,
      Vector(store, scheduler),
      Vector(
        ModuleInstanceEdge(
          store.identity, "descriptor", scheduler.identity, "descriptor"),
        ModuleInstanceEdge(
          scheduler.identity, "histogram_read",
          store.identity, "histogram_read"),
        ModuleInstanceEdge(
          store.identity, "histogram_out",
          scheduler.identity, "histogram_in"),
        ModuleInstanceEdge(
          scheduler.identity, "codebook_read",
          store.identity, "codebook_read"),
        ModuleInstanceEdge(
          store.identity, "codebook_out",
          scheduler.identity, "codebook_in"),
        ModuleInstanceEdge(
          scheduler.identity, "tree_read", store.identity, "tree_read"),
        ModuleInstanceEdge(
          store.identity, "tree_out", scheduler.identity, "tree_in")))
  }
}
