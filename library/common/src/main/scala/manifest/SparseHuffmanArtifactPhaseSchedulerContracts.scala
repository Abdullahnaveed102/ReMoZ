/*
 * ReMoZ | manifest | SparseHuffmanArtifactPhaseSchedulerContracts
 *
 * Native store/scheduler graph for the fully runtime-validated mode.
 * - Methods: reuseCommand, completion, scheduler.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Native contract for the scalar parent that time-shares one addressed
  * sparse-Huffman artifact set across cost, tree, and prefix phases.
  */
object SparseHuffmanArtifactPhaseSchedulerContracts {
  val schedulerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.control.sparse-huffman-artifact-phase-scheduler"
  )
  val reuseCommandSchema =
    "modularhwcomp.record.sparse-huffman-artifact-reuse-command"
  val completionSchema =
    "modularhwcomp.record.sparse-huffman-artifact-phase-completion"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map {
      case (name, value) => RecordParameterBinding(name, value)
    }
  )

  def reuseCommand(frameIdBits: Int): PayloadType.Record = {
    require(frameIdBits >= 1, "reuse-command frameIdBits must be positive")
    record(
      reuseCommandSchema,
      "encode-bits" -> "1",
      "frame-id-bits" -> frameIdBits.toString
    )
  }

  def completion(frameIdBits: Int): PayloadType.Record = {
    require(frameIdBits >= 1, "completion frameIdBits must be positive")
    record(
      completionSchema,
      "frame-id-bits" -> frameIdBits.toString,
      "qualification" -> "analysis-or-final-bit-accepted"
    )
  }

  private def inputPayload(
      contract: ModuleContract,
      name: String
  ): PayloadType = contract.inputs.find(_.name == name)
    .getOrElse(throw new IllegalStateException(
      contract.identity.toString + " has no input named " + name))
    .payload

  private def outputPayload(
      contract: ModuleContract,
      name: String
  ): PayloadType = contract.outputs.find(_.name == name)
    .getOrElse(throw new IllegalStateException(
      contract.identity.toString + " has no output named " + name))
    .payload

  def scheduler(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      validateTreeTraversal: Boolean = false,
      validateCodebook: Boolean = false
  ): ModuleContract = {
    require(
      maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1,
      "scheduler maxFrameSymbols exceeds the safe +1 range"
    )
    require(
      maxCodeEntries >= 2 &&
        maxCodeEntries <= maxFrameSymbols &&
        maxCodeEntries <= Int.MaxValue / 2,
      "scheduler maxCodeEntries is outside the safe 2*N-1 range"
    )
    require(
      maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1,
      "scheduler maxCodeBits exceeds the safe +1 range"
    )
    require(
      BigInt(maxFrameSymbols) * BigInt(maxCodeBits) <= Int.MaxValue,
      "scheduler maximum entropy-bit capacity exceeds the Int range"
    )

    val counter =
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits
      )
    val traversal =
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits,
        frameIdBits, validateTreeTraversal
      )
    val prefix =
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits, validateCodebook
      )

    // The runtime-validated graph consumes the local store's structural
    // provenance.  The production PEH parent instead connects the coherent
    // artifact builder directly and disables both redundant validators.  Its
    // descriptor and histogram must therefore retain their stronger
    // builder-validated provenance at this public boundary rather than being
    // mislabeled as local-shape-only data.
    val usesCoherentOwner = !validateTreeTraversal && !validateCodebook
    val descriptorPayload =
      if (usesCoherentOwner)
        StreamedSparseHuffmanContracts.coherentArtifactDescriptor(
          symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits,
          frameIdBits)
      else inputPayload(counter, "descriptor")
    val histogramPayload =
      if (usesCoherentOwner)
        StreamedSparseHuffmanContracts.coherentHistogramBeat(
          symbolBits, maxFrameSymbols, maxCodeEntries)
      else inputPayload(counter, "histogram_in")

    val descriptorSemantics = PortSemantics(
      PortRole.Metadata, TransferProtocol.ReadyValid,
      BoundarySemantics.Frame, OrderingSemantics.InOrder)
    val requestSemantics = PortSemantics(
      PortRole.Metadata, TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
    val responseSemantics = PortSemantics(
      PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed, OrderingSemantics.InOrder)
    val frameData = PortSemantics(
      PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Frame, OrderingSemantics.InOrder)
    val frameCommand = PortSemantics(
      PortRole.Configuration, TransferProtocol.ReadyValid,
      BoundarySemantics.Configuration, OrderingSemantics.InOrder)
    val framePulse = PortSemantics(
      PortRole.Status, TransferProtocol.ValidPulse,
      BoundarySemantics.Frame, OrderingSemantics.InOrder)
    val frameStatus = PortSemantics(
      PortRole.Status, TransferProtocol.Combinational,
      BoundarySemantics.Frame, OrderingSemantics.InOrder)

    ModuleContract(
      identity = schedulerIdentity,
      displayName = "Shared sparse-Huffman artifact phase scheduler",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "descriptor", PortDirection.Input,
          descriptorPayload, descriptorSemantics,
          "one owner descriptor is retained and separately delivered to all " +
            "three children; replacement waits for completion or drained error"
        ),
        PortContract(
          "histogram_read", PortDirection.Output,
          outputPayload(counter, "histogram_read"), requestSemantics,
          "entropy-phase histogram request, stable until accepted"
        ),
        PortContract(
          "histogram_in", PortDirection.Input,
          histogramPayload, responseSemantics,
          "the channel stays connected while malformed-peer obligations drain"
        ),
        PortContract(
          "codebook_read", PortDirection.Output,
          outputPayload(prefix, "codebook_read"), requestSemantics,
          "one physical port time-shared by entropy then prefix phases"
        ),
        PortContract(
          "codebook_in", PortDirection.Input,
          inputPayload(prefix, "codebook_in"), responseSemantics,
          if (validateCodebook)
            "local-shape-checked codebook replay receives runtime prefix validation"
          else
            "trusted replay requires producer-validated prefix-free provenance"
        ),
        PortContract(
          "tree_read", PortDirection.Output,
          outputPayload(traversal, "tree_read"), requestSemantics,
          "tree-phase creation-order request, one outstanding at a time"
        ),
        PortContract(
          "tree_in", PortDirection.Input,
          inputPayload(traversal, "tree_in"), responseSemantics,
          if (validateTreeTraversal)
            "local-shape replay receives runtime unique-reachability validation"
          else
            "trusted traversal requires deterministic builder-validated provenance"
        ),
        PortContract(
          "entropy", PortDirection.Output,
          outputPayload(counter, "out"), frameData,
          "one exact weighted bit count accepted before reuse is admitted"
        ),
        PortContract(
          "reuse", PortDirection.Input,
          reuseCommand(frameIdBits), frameCommand,
          "matching frameId selects analysis-only completion or tree then prefix"
        ),
        PortContract(
          "tree", PortDirection.Output,
          outputPayload(traversal, "out"), frameData,
          "the complete preorder must retire before codebook loading starts; " +
            "late faults do not roll back an accepted prefix"
        ),
        PortContract(
          "symbols", PortDirection.Input,
          inputPayload(prefix, "in"), frameData,
          "the descriptor-sized source replay; a missing tail has no timeout"
        ),
        PortContract(
          "bits", PortDirection.Output,
          outputPayload(prefix, "out"), frameData,
          "exact MSB-first bits; completion follows final-bit acceptance"
        ),
        PortContract(
          "complete", PortDirection.Output,
          completion(frameIdBits), framePulse,
          "one frameId pulse after analysis-only reuse or final bit; the store " +
            "is not released and a downstream byte packer is not observed"
        ),
        PortContract(
          "error", PortDirection.Output,
          errorPayload, framePulse,
          "one error and no completion; entropy faults are withheld until every " +
            "accepted histogram/codebook peer drains; escaped tree/bit prefixes " +
            "are not rolled back"
        ),
        PortContract(
          "busy", PortDirection.Output,
          busyPayload, frameStatus,
          "high through completion or peer drain, including indefinite waits; " +
            "low on the deferred error pulse when store release is safe"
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
        "symbol-bits" -> symbolBits.toString,
        "validate-codebook" -> validateCodebook.toString,
        "validate-tree-traversal" -> validateTreeTraversal.toString
      )
    )
  }
}

/** Native store/scheduler graph for the fully runtime-validated mode. */
object SparseHuffmanArtifactPhaseSchedulerInstanceGraphs {
  val checkedSharedStoreIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.graph.sparse-huffman-checked-shared-artifact-schedule"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /**
    * Exposes the descriptor plus all three request/response pairs.
    * Loading, release, status, source replay, output sinks, and reset remain
    * external. Trusted modes reject this local-shape-only generic-store graph.
    */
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
      "generic local-shape store graph requires both runtime validators"
    )
    val store = entry(
      "artifact-store",
      SparseHuffmanAddressedStorageContracts.addressedStore(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits, useBlockRamHint, useExplicitBlockRam,
        registerCodebookWrites
      )
    )
    val scheduler = entry(
      "artifact-scheduler",
      SparseHuffmanArtifactPhaseSchedulerContracts.scheduler(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        metadataBits, frameIdBits, validateTreeTraversal, validateCodebook
      )
    )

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
          scheduler.identity, "tree_read",
          store.identity, "tree_read"),
        ModuleInstanceEdge(
          store.identity, "tree_out",
          scheduler.identity, "tree_in")
      )
    )
  }
}
