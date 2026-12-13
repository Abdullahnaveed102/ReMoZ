/*
 * ReMoZ | manifest | HpezFp32EntropyArtifactScheduler16x16Contracts
 *
 * Strict public contract for HPEZ Q2 index replay, Huffman analysis, and reuse.
 * - Method: implementation.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Strict public contract for HPEZ Q2 index replay, Huffman analysis, and reuse.
  *
  * This family service does not redefine the generic artifact types. Its
  * external dense channel is exactly the canonical addressed dense/side-store
  * type, and its entropy, tree, bit, reuse, and completion ports are exactly
  * the generic wide-Huffman scheduler types.
  */
object HpezFp32EntropyArtifactScheduler16x16Contracts {
  val serviceIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-entropy-artifact-scheduler-16x16")

  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val request = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
  private val response = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val command = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val pulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def input(contract: ModuleContract, name: String): PayloadType =
    contract.inputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no input named $name")).payload

  private def output(contract: ModuleContract, name: String): PayloadType =
    contract.outputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no output named $name")).payload

  private val sourceStore = DenseSideFrameStorageContracts.frameStoreAddressed(
    denseBits = 16,
    sideBits = 32,
    maxDenseItems = 256,
    maxSideItems = 256,
    frameIdBits = 16,
    metadataBits = 256,
    sideSentinel = Some(0),
    useExplicitBlockRam = true)
  private val artifactStore =
    StreamedSparseHuffmanContracts
      .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
        symbolBits = 16,
        maxFrameSymbols = 256,
        maxCodeEntries = 256,
        maxCodeBits = 16,
        metadataBits = 265,
        frameIdBits = 16,
        useExplicitBlockRam = true,
        registerCodebookWrites = false,
        deriveMetadataFromZeroSymbol = false,
        useDenseCounterHistogram = false)
  private val scheduler = SparseWideHuffmanArtifactContracts.scheduler(
    symbolBits = 16,
    maxFrameSymbols = 256,
    maxCodeEntries = 256,
    maxCodeBits = 16,
    metadataBits = 265,
    frameIdBits = 16,
    validateTreeTraversal = false,
    validateCodebook = false,
    trustCoherentProducer = true)

  val service: ModuleContract = ModuleContract(
    identity = serviceIdentity,
    displayName = "HPEZ Q2 FP32 retained-index Huffman artifact scheduler",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.BitstreamEntropy,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "descriptor", PortDirection.Input, output(sourceStore, "descriptor"),
        frameMetadata,
        "one exact 256-index HPEZ retained-frame descriptor; metadata bits " +
          "255:0 are four binary64 level bounds and sideCount is unpredictable count"),
      PortContract(
        "dense_in", PortDirection.Input, output(sourceStore, "dense_out"),
        response,
        "one exact response per issued sequential address; index zero must agree " +
          "with needsSide and denotes an HPEZ unpredictable sample"),
      PortContract(
        "reuse", PortDirection.Input, input(scheduler, "reuse"), command,
        "matching frame id selects analysis-only completion or a second replay " +
          "followed by exact preorder-tree and prefix-bit emission"),
      PortContract(
        "release", PortDirection.Input, input(artifactStore, "release"), command,
        "matching frame id releases only the internal Huffman artifact after " +
          "completion and artifact-descriptor retirement"),
      PortContract(
        "dense_read", PortDirection.Output, input(sourceStore, "dense_read"),
        request,
        "one sequential addressed read at a time for build or encode replay; " +
          "the caller retains and separately releases the source dense/side store"),
      PortContract(
        "artifact", PortDirection.Output, output(artifactStore, "descriptor"),
        frameMetadata,
        "exact 16-bit alphabet artifact; metadata[255:0] preserves level bounds " +
          "and metadata[264:256] records the unpredictable count"),
      PortContract(
        "entropy", PortDirection.Output, output(scheduler, "entropy"),
        frameData,
        "exact frequency-weighted Huffman payload bit count before reuse selection"),
      PortContract(
        "tree", PortDirection.Output, output(scheduler, "tree"), frameData,
        "complete deterministic preorder tree when encode reuse is selected"),
      PortContract(
        "bits", PortDirection.Output, output(scheduler, "bits"), frameData,
        "exact MSB-first Huffman payload bits after the second source replay"),
      PortContract(
        "complete", PortDirection.Output, output(scheduler, "complete"), pulse,
        "one frame-id pulse after analysis-only decision or final encoded bit"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), pulse,
        "one registered descriptor, replay, artifact-store, or scheduler fault; " +
          "the owned internal child graph resets without releasing the source store"),
      PortContract(
        "busy", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.busy-flag"), status,
        "high from source-descriptor acceptance until internal artifact release")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-q2-index-huffman",
      "artifact-metadata-bits" -> "265",
      "extent" -> "16x16",
      "max-code-bits" -> "16",
      "max-code-entries" -> "256",
      "source-metadata-bits" -> "256",
      "storage" -> "explicit-block-ram",
      "symbol-bits" -> "16"))
}

/** Direct native data/read edges instantiated by the HPEZ entropy service. */
object HpezFp32EntropyArtifactScheduler16x16InstanceGraphs {
  val implementationIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-entropy-artifact-scheduler-16x16")

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def implementation:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val replay = entry(
      "dense-symbol-replay",
      DenseSideAddressedSymbolReplayContracts.replay(
        symbolBits = 16,
        sideBits = 32,
        maxFrameItems = 256,
        maxSideItems = 256,
        frameIdBits = 16,
        metadataBits = 256,
        sideSentinel = Some(0)))
    val store = entry(
      "huffman-artifact-store",
      StreamedSparseHuffmanContracts
        .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
          symbolBits = 16,
          maxFrameSymbols = 256,
          maxCodeEntries = 256,
          maxCodeBits = 16,
          metadataBits = 265,
          frameIdBits = 16,
          useExplicitBlockRam = true,
          registerCodebookWrites = false,
          deriveMetadataFromZeroSymbol = false,
          useDenseCounterHistogram = false))
    val scheduler = entry(
      "wide-artifact-scheduler",
      SparseWideHuffmanArtifactContracts.scheduler(
        symbolBits = 16,
        maxFrameSymbols = 256,
        maxCodeEntries = 256,
        maxCodeBits = 16,
        metadataBits = 265,
          frameIdBits = 16,
          validateTreeTraversal = false,
          validateCodebook = false,
          trustCoherentProducer = true))

    ModuleInstanceGraph.build(
      implementationIdentity,
      Vector(replay, store, scheduler),
      Vector(
        ModuleInstanceEdge(replay.identity, "out", store.identity, "in"),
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
