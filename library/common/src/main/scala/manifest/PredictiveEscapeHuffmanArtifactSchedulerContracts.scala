/*
 * ReMoZ | manifest | PredictiveEscapeHuffmanArtifactSchedulerContracts
 *
 * Native contract for the connected PEH1 sparse-Huffman artifact service.
 * - Methods: scheduler, connected.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Native contract for the connected PEH1 sparse-Huffman artifact service.
  *
  * This is deliberately a family integration boundary, not another generic
  * Huffman primitive.  Its children retain their generic contracts: one owner
  * builds and stores a coherent histogram/tree/codebook artifact, one phase
  * scheduler time-shares that artifact across entropy counting, preorder tree
  * replay, and prefix encoding, and the two serializers emit tree and entropy
  * bytes.  The parent observes final-byte acceptance before completion and
  * keeps release explicit so a caller cannot confuse logical completion with
  * destruction of the retained artifact.
  */
object PredictiveEscapeHuffmanArtifactSchedulerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.predictiveescapehuffman.huffman-artifact-byte-scheduler")

  val completionSchema =
    "modularhwcomp.record.owned-huffman-byte-scheduler-completion"

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val metadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val pulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private def input(contract: ModuleContract, name: String): PayloadType =
    contract.inputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no input named $name")).payload

  private def output(contract: ModuleContract, name: String): PayloadType =
    contract.outputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no output named $name")).payload

  private def completion(frameIdBits: Int): PayloadType.Record = {
    require(frameIdBits >= 1, "completion frameIdBits must be positive")
    PayloadType.Record(
      completionSchema,
      Vector(
        RecordParameterBinding("frame-id-bits", frameIdBits.toString),
        RecordParameterBinding(
          "qualification", "analysis-closed-or-final-entropy-byte-accepted")))
  }

  def scheduler(
      maxFrameSamples: Int = 4096,
      maxCodeEntries: Int = 128,
      maxCodeBits: Int = 127,
      metadataBits: Int = 32,
      useExplicitBlockRam: Boolean = true,
      validateTreeTraversal: Boolean = false,
      validateCodebook: Boolean = false,
      registerCodebookWrites: Boolean = false,
      deriveMetadataFromZeroSymbol: Boolean = false,
      useDenseCounterHistogram: Boolean = false
  ): ModuleContract = {
    require(maxFrameSamples >= 2 && maxFrameSamples <= 4096,
      "PEH Huffman frame capacity must be in [2, 4096]")
    require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSamples,
      "PEH Huffman code-entry capacity must be in [2, maxFrameSamples]")
    require(maxCodeEntries <= 128,
      "PEH Huffman seven-bit symbols support at most 128 entries")
    require(maxCodeBits >= 1 && maxCodeBits <= 127,
      "PEH Huffman code width must be in [1, 127]")
    require(metadataBits >= 1, "PEH Huffman metadata width must be positive")

    val store = StreamedSparseHuffmanContracts
      .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
        symbolBits = 7,
        maxFrameSymbols = maxFrameSamples,
        maxCodeEntries = maxCodeEntries,
        maxCodeBits = maxCodeBits,
        metadataBits = metadataBits,
        frameIdBits = 16,
        useExplicitBlockRam = useExplicitBlockRam,
        registerCodebookWrites = registerCodebookWrites,
        deriveMetadataFromZeroSymbol = deriveMetadataFromZeroSymbol,
        useDenseCounterHistogram = useDenseCounterHistogram)
    val phase = SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
      symbolBits = 7,
      maxFrameSymbols = maxFrameSamples,
      maxCodeEntries = maxCodeEntries,
      maxCodeBits = maxCodeBits,
      metadataBits = metadataBits,
      frameIdBits = 16,
      validateTreeTraversal = validateTreeTraversal,
      validateCodebook = validateCodebook)
    val treeSerializer = CompactHuffmanTreeByteContracts.serializer(
      symbolBits = 7, sampleBits = 8, maxCodeEntries = maxCodeEntries)
    val entropyPacker = MsbHuffmanContracts.msbEntropyBitToByte(
      maxBits = maxFrameSamples * maxCodeBits, frameIdBits = 16)

    ModuleContract(
      identity = identity,
      displayName = "Connected PEH1 owned sparse-Huffman byte scheduler",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, input(store, "cfg"), configuration,
          "starts one nonempty symbol frame and one retained artifact lifetime"),
        PortContract(
          "in", PortDirection.Input, input(store, "in"), frameData,
          "exactly the configured seven-bit symbol frame used to build one coherent artifact"),
        PortContract(
          "artifact", PortDirection.Output, output(store, "descriptor"), metadata,
          "the coherent owner descriptor is copied only after the phase scheduler accepts it"),
        PortContract(
          "entropy", PortDirection.Output, output(phase, "entropy"), frameData,
          "exact weighted bit count from the retained histogram and codebook; acceptance enables reuse"),
        PortContract(
          "reuse", PortDirection.Input, input(phase, "reuse"), configuration,
          "matching frameId selects analysis-only closure or serialized tree then prefix encoding"),
        PortContract(
          "tree_bytes", PortDirection.Output,
          output(treeSerializer, "out"), frameData,
          "compact preorder tag/leaf bytes emitted before prefix encoding starts"),
        PortContract(
          "symbols", PortDirection.Input, input(phase, "symbols"), frameData,
          "an exact descriptor-sized replay used only for the selected encode path"),
        PortContract(
          "entropy_bytes", PortDirection.Output,
          output(entropyPacker, "out"), frameData,
          "MSB-first bytes with canonical zero low padding in the final byte"),
        PortContract(
          "release", PortDirection.Input, input(store, "release"), configuration,
          "explicit exact-frameId retirement; readiness proves descriptor, read, response, and held-output state is idle"),
        PortContract(
          "complete", PortDirection.Output, completion(16), pulse,
          "analysis-only completion or final entropy-byte acceptance; it never implies artifact release"),
        PortContract(
          "error", PortDirection.Output, errorPayload, pulse,
          "one retained child or cross-stream consistency fault; escaped byte prefixes must be discarded by the enclosing format"),
        PortContract(
          "busy", PortDirection.Output, busyPayload, status,
          "high while construction, ownership, analysis, serialization, replay, held metadata, or deferred error remains")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.FamilyCore("predictiveescapehuffman"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "derive-metadata-from-zero-symbol" ->
          deriveMetadataFromZeroSymbol.toString,
        "max-code-bits" -> maxCodeBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-samples" -> maxFrameSamples.toString,
        "metadata-bits" -> metadataBits.toString,
        "register-codebook-writes" -> registerCodebookWrites.toString,
        "use-dense-counter-histogram" -> useDenseCounterHistogram.toString,
        "use-explicit-block-ram" -> useExplicitBlockRam.toString,
        "validate-codebook" -> validateCodebook.toString,
        "validate-tree-traversal" -> validateTreeTraversal.toString))
  }
}

/**
  * Direct child connections instantiated by the connected PEH1 parent.
  *
  * Configuration derived from entropy count, final-byte observation, error
  * arbitration, and explicit release admission are parent control logic rather
  * than direct edges.  They are therefore specified by the parent contract
  * above and exercised by the parent RTL test instead of being hidden in this
  * typed data-plane graph.
  */
object PredictiveEscapeHuffmanArtifactSchedulerInstanceGraphs {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.graph.predictiveescapehuffman-owned-huffman-byte-path")

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def connected(
      maxFrameSamples: Int = 4096,
      maxCodeEntries: Int = 128,
      maxCodeBits: Int = 127,
      metadataBits: Int = 32,
      useExplicitBlockRam: Boolean = true,
      validateTreeTraversal: Boolean = false,
      validateCodebook: Boolean = false,
      registerCodebookWrites: Boolean = false,
      deriveMetadataFromZeroSymbol: Boolean = false,
      useDenseCounterHistogram: Boolean = false
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val store = entry(
      "artifact-store",
      StreamedSparseHuffmanContracts
        .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
          7, maxFrameSamples, maxCodeEntries, maxCodeBits, metadataBits, 16,
          useExplicitBlockRam, registerCodebookWrites,
          deriveMetadataFromZeroSymbol, useDenseCounterHistogram))
    val scheduler = entry(
      "phase-scheduler",
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        7, maxFrameSamples, maxCodeEntries, maxCodeBits, metadataBits, 16,
        validateTreeTraversal, validateCodebook))
    val treeSerializer = entry(
      "tree-byte-serializer",
      CompactHuffmanTreeByteContracts.serializer(
        7, 8, maxCodeEntries))
    val entropyPacker = entry(
      "entropy-byte-packer",
      MsbHuffmanContracts.msbEntropyBitToByte(
        maxFrameSamples * maxCodeBits, 16))

    ModuleInstanceGraph.build(
      identity,
      Vector(store, scheduler, treeSerializer, entropyPacker),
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
          store.identity, "tree_out", scheduler.identity, "tree_in"),
        ModuleInstanceEdge(
          scheduler.identity, "tree", treeSerializer.identity, "in"),
        ModuleInstanceEdge(
          scheduler.identity, "bits", entropyPacker.identity, "in")))
  }
}
