/*
 * ReMoZ | manifest | DenseSideFrameStorageContracts
 *
 * Native contracts for canonical dense/optional-side frame storage.
 * - Methods: frameConfig, canonicalStoredFrame, sequentialMetadata.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Native contracts for canonical dense/optional-side frame storage.
  *
  * Whole-record transport, sequential replay, and retained addressed ownership
  * are deliberately distinct schemas even where Chisel bundles have the same
  * physical fields. Sentinel-constrained readers accept a strict semantic
  * subset of the generic writer output and therefore require an explicit proof
  * or adapter before direct composition.
  */
object DenseSideFrameStorageContracts {
  val writerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.storage.dense-side-frame-writer"
  )
  val readerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.storage.dense-side-frame-reader"
  )
  val addressedReaderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.storage.dense-side-frame-reader-addressed"
  )
  val addressedStoreIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.storage.dense-side-frame-store-addressed"
  )

  val configSchema =
    "modularhwcomp.record.dense-side-frame-config"
  val canonicalStoredFrameSchema =
    "modularhwcomp.record.canonical-dense-side-stored-frame"
  val sequentialMetadataSchema =
    "modularhwcomp.record.dense-side-sequential-metadata"
  val addressedDescriptorSchema =
    "modularhwcomp.record.owned-dense-side-addressed-descriptor"
  val denseReadRequestSchema =
    "modularhwcomp.record.dense-side-dense-read-request"
  val sideReadRequestSchema =
    "modularhwcomp.record.dense-side-side-read-request"
  val denseReadResponseSchema =
    "modularhwcomp.record.dense-side-dense-read-response"
  val sideReadResponseSchema =
    "modularhwcomp.record.dense-side-side-read-response"
  val releaseSchema =
    "modularhwcomp.record.dense-side-frame-release"
  val statusSchema =
    "modularhwcomp.record.stream-status"

  private val errorPayload = PayloadType.Record(statusSchema)

  private val configSemantics = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val beatData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Beat,
    OrderingSemantics.InOrder
  )
  private val frameMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val readRequestSemantics = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed,
    OrderingSemantics.ExplicitAddress
  )
  private val readResponseSemantics = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed,
    OrderingSemantics.InOrder
  )
  private val mixedError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.Unordered
  )
  private val frameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  private def countBits(maxInclusive: Int): Int = {
    require(
      maxInclusive >= 1 && maxInclusive <= Int.MaxValue - 1,
      "dense/side count capacity is outside the safe RTL +1 range"
    )
    Integer.SIZE - Integer.numberOfLeadingZeros(maxInclusive)
  }

  private def indexBits(capacity: Int): Int = {
    require(capacity >= 2, "addressed dense/side capacity must be at least two")
    Integer.SIZE - Integer.numberOfLeadingZeros(capacity - 1)
  }

  private def requireBaseline(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int,
      metadataBits: Int
  ): Unit = {
    require(denseBits >= 1, "denseBits must be positive")
    require(sideBits >= 1, "sideBits must be positive")
    countBits(maxDenseItems)
    countBits(maxSideItems)
    require(
      maxSideItems <= maxDenseItems,
      "maxSideItems cannot exceed maxDenseItems"
    )
    require(frameIdBits >= 1, "frameIdBits must be positive")
    require(metadataBits >= 1, "metadataBits must be positive")
  }

  private def requireAddressed(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int,
      metadataBits: Int,
      sideSentinel: Option[BigInt],
      useBlockRamHint: Boolean,
      useExplicitBlockRam: Boolean
  ): Unit = {
    requireBaseline(
      denseBits,
      sideBits,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    )
    require(
      denseBits <= Int.MaxValue - 1,
      "addressed denseBits exceeds the safe packed-row +1 range"
    )
    require(
      maxDenseItems >= 2 && maxSideItems >= 2,
      "addressed dense/side capacities must both be at least two"
    )
    require(
      !(useBlockRamHint && useExplicitBlockRam),
      "inferred-memory hint and explicit block RAM are separate candidates"
    )
    sideSentinel.foreach { sentinel =>
      require(
        sentinel >= 0 && sentinel.bitLength <= denseBits,
        "side sentinel is outside the dense field"
      )
    }
  }

  private def replayExpansion(
      maxDenseItems: Int,
      maxSideItems: Int
  ): Int = {
    val expansion =
      BigInt(maxDenseItems) + BigInt(maxSideItems) + BigInt(1)
    require(
      expansion <= Int.MaxValue,
      "maximum metadata plus dense/side replay exceeds the Int range"
    )
    expansion.toInt
  }

  private def sentinelBindings(
      sideSentinel: Option[BigInt]
  ): Vector[(String, String)] = sideSentinel match {
    case Some(value) => Vector(
      "sentinel-relation" -> "dense-equals-sentinel-iff-needs-side",
      "sentinel-value" -> value.toString
    )
    case None => Vector(
      "sentinel-relation" -> "not-required",
      "sentinel-value" -> "none"
    )
  }

  def frameConfig(
      maxDenseItems: Int,
      frameIdBits: Int,
      metadataBits: Int
  ): PayloadType.Record = {
    countBits(maxDenseItems)
    require(frameIdBits >= 1, "frameIdBits must be positive")
    require(metadataBits >= 1, "metadataBits must be positive")
    record(
      configSchema,
      "dense-count-bits" -> countBits(maxDenseItems).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-dense-items" -> maxDenseItems.toString,
      "metadata-bits" -> metadataBits.toString
    )
  }

  /**
    * Canonical frame-wide vectors. The sideSentinel argument denotes a proven
    * relation, not merely a consumer-side runtime option.
    */
  def canonicalStoredFrame(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int,
      metadataBits: Int,
      sideSentinel: Option[BigInt] = None
  ): PayloadType.Record = {
    requireBaseline(
      denseBits,
      sideBits,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    )
    sideSentinel.foreach { sentinel =>
      require(
        sentinel >= 0 && sentinel.bitLength <= denseBits,
        "stored-frame sentinel proof is outside the dense field"
      )
    }
    record(
      canonicalStoredFrameSchema,
      (Vector(
        "canonical-padding" -> "unused-dense-bitmap-side-zero",
        "dense-bits" -> denseBits.toString,
        "dense-count-bits" -> countBits(maxDenseItems).toString,
        "frame-id-bits" -> frameIdBits.toString,
        "max-dense-items" -> maxDenseItems.toString,
        "max-side-items" -> maxSideItems.toString,
        "metadata-bits" -> metadataBits.toString,
        "side-bits" -> sideBits.toString,
        "side-cardinality" -> "popcount-used-needs-side",
        "side-count-bits" -> countBits(maxSideItems).toString
      ) ++ sentinelBindings(sideSentinel)): _*
    )
  }

  def sequentialMetadata(
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int,
      metadataBits: Int
  ): PayloadType.Record = {
    requireBaseline(
      denseBits = 1,
      sideBits = 1,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    )
    record(
      sequentialMetadataSchema,
      "delivery" -> "before-independent-dense-side-replay",
      "dense-count-bits" -> countBits(maxDenseItems).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-dense-items" -> maxDenseItems.toString,
      "max-side-items" -> maxSideItems.toString,
      "metadata-bits" -> metadataBits.toString,
      "side-count-bits" -> countBits(maxSideItems).toString
    )
  }

  def addressedDescriptor(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int,
      metadataBits: Int,
      sideSentinel: Option[BigInt]
  ): PayloadType.Record = {
    requireBaseline(
      denseBits,
      sideBits,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    )
    record(
      addressedDescriptorSchema,
      (Vector(
        "capture-validation" ->
          "markers-cardinality-capacity-and-configured-sentinel",
        "dense-bits" -> denseBits.toString,
        "dense-count-bits" -> countBits(maxDenseItems).toString,
        "frame-id-bits" -> frameIdBits.toString,
        "max-dense-items" -> maxDenseItems.toString,
        "max-side-items" -> maxSideItems.toString,
        "metadata-bits" -> metadataBits.toString,
        "ownership" -> "retained-until-exact-frame-id-release",
        "side-bits" -> sideBits.toString,
        "side-count-bits" -> countBits(maxSideItems).toString
      ) ++ sentinelBindings(sideSentinel)): _*
    )
  }

  def denseReadRequest(maxDenseItems: Int): PayloadType.Record = record(
    denseReadRequestSchema,
    "address-bits" -> indexBits(maxDenseItems).toString,
    "address-kind" -> "dense-item",
    "capacity" -> maxDenseItems.toString
  )

  def sideReadRequest(maxSideItems: Int): PayloadType.Record = record(
    sideReadRequestSchema,
    "address-bits" -> indexBits(maxSideItems).toString,
    "address-kind" -> "side-item",
    "capacity" -> maxSideItems.toString
  )

  def denseReadResponse(
      denseBits: Int,
      maxDenseItems: Int
  ): PayloadType.Record = {
    require(denseBits >= 1, "denseBits must be positive")
    indexBits(maxDenseItems)
    record(
      denseReadResponseSchema,
      "address-markers" -> "derived-frame-start-end",
      "capacity" -> maxDenseItems.toString,
      "dense-bits" -> denseBits.toString,
      "response-for" -> "dense-read"
    )
  }

  def sideReadResponse(
      sideBits: Int,
      maxSideItems: Int
  ): PayloadType.Record = {
    require(sideBits >= 1, "sideBits must be positive")
    indexBits(maxSideItems)
    record(
      sideReadResponseSchema,
      "capacity" -> maxSideItems.toString,
      "response-for" -> "side-read",
      "side-bits" -> sideBits.toString
    )
  }

  def release(frameIdBits: Int): PayloadType.Record = {
    require(frameIdBits >= 1, "release frameIdBits must be positive")
    record(
      releaseSchema,
      "frame-id-bits" -> frameIdBits.toString,
      "ownership-rule" -> "exact-live-frame-id"
    )
  }

  def frameWriter(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int = 16,
      metadataBits: Int = 32
  ): ModuleContract = {
    requireBaseline(
      denseBits, sideBits, maxDenseItems, maxSideItems,
      frameIdBits, metadataBits)
    ModuleContract(
      identity = writerIdentity,
      displayName = "Canonical dense/side frame writer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          frameConfig(maxDenseItems, frameIdBits, metadataBits),
          configSemantics,
          "one bounded nonzero dense count opens a frame; malformed config is " +
            "consumed with a same-transfer error, and data cannot transfer on " +
            "the config acceptance edge"
        ),
        PortContract(
          "dense", PortDirection.Input,
          DenseSideContracts.densePayload(denseBits),
          frameData,
          "exactly cfg.denseCount ordered marked beats; needsSide derives the " +
            "required side cardinality without assigning a sentinel meaning"
        ),
        PortContract(
          "side", PortDirection.Input,
          DenseSideContracts.sidePayload(sideBits),
          beatData,
          "independently stalled ordered values; a missing required tail has no " +
            "timeout, while excess values after dense completion are rejected"
        ),
        PortContract(
          "out", PortDirection.Output,
          canonicalStoredFrame(
            denseBits, sideBits, maxDenseItems, maxSideItems,
            frameIdBits, metadataBits),
          frameData,
          "one stable canonical zero-padded record after dense completion and " +
            "exact side cardinality; malformed partial capture is never exposed"
        ),
        PortContract(
          "error", PortDirection.Output,
          errorPayload, mixedError,
          "same-transfer unbackpressured UnsupportedConfig, CapacityExceeded, " +
            "or ProtocolViolation; a data fault aborts the partial frame and no " +
            "error recovery output is emitted"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = Some(readerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "dense-bits" -> denseBits.toString,
        "frame-id-bits" -> frameIdBits.toString,
        "max-dense-items" -> maxDenseItems.toString,
        "max-side-items" -> maxSideItems.toString,
        "metadata-bits" -> metadataBits.toString,
        "side-bits" -> sideBits.toString
      )
    )
  }

  def frameReader(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int = 16,
      metadataBits: Int = 32,
      captureBeforeValidation: Boolean = false
  ): ModuleContract = {
    requireBaseline(
      denseBits, sideBits, maxDenseItems, maxSideItems,
      frameIdBits, metadataBits)
    val expansion = replayExpansion(maxDenseItems, maxSideItems)
    ModuleContract(
      identity = readerIdentity,
      displayName = "Canonical dense/side frame reader",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          canonicalStoredFrame(
            denseBits, sideBits, maxDenseItems, maxSideItems,
            frameIdBits, metadataBits),
          frameData,
          "one canonical frame-wide record; counts, exact side cardinality, and " +
            "all unused vector fields are checked before any output is exposed"
        ),
        PortContract(
          "metadata", PortDirection.Output,
          sequentialMetadata(
            maxDenseItems, maxSideItems, frameIdBits, metadataBits),
          frameMetadata,
          "one stable metadata beat must transfer before either replay stream"
        ),
        PortContract(
          "dense", PortDirection.Output,
          DenseSideContracts.densePayload(denseBits),
          frameData,
          "all used dense beats in order with regenerated exact frame markers, " +
            "independently stalled from side replay"
        ),
        PortContract(
          "side", PortDirection.Output,
          DenseSideContracts.sidePayload(sideBits),
          beatData,
          "all declared side values in order, independently stalled from dense"
        ),
        PortContract(
          "error", PortDirection.Output,
          errorPayload, frameError,
          "same-transfer unbackpressured ProtocolViolation for a malformed " +
            "record; no metadata, dense, or side prefix is exposed"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(expansion),
      inverse = Some(writerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "capture-before-validation" -> captureBeforeValidation.toString,
        "dense-bits" -> denseBits.toString,
        "frame-id-bits" -> frameIdBits.toString,
        "max-dense-items" -> maxDenseItems.toString,
        "max-side-items" -> maxSideItems.toString,
        "metadata-bits" -> metadataBits.toString,
        "side-bits" -> sideBits.toString
      )
    )
  }

  def frameReaderAddressed(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int = 16,
      metadataBits: Int = 32,
      sideSentinel: Option[BigInt] = None,
      useBlockRamHint: Boolean = false,
      useExplicitBlockRam: Boolean = false
  ): ModuleContract = {
    requireAddressed(
      denseBits, sideBits, maxDenseItems, maxSideItems,
      frameIdBits, metadataBits, sideSentinel,
      useBlockRamHint, useExplicitBlockRam)
    val expansion = replayExpansion(maxDenseItems, maxSideItems)
    ModuleContract(
      identity = addressedReaderIdentity,
      displayName = "Sequentially captured addressed dense/side reader",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          canonicalStoredFrame(
            denseBits, sideBits, maxDenseItems, maxSideItems,
            frameIdBits, metadataBits, sideSentinel),
          frameData,
          "the source holds one complete record stable while every dense and " +
            "side slot is scanned; ready is delayed until final capture, a " +
            "withdrawn source has no timeout, and configured sentinel provenance " +
            "is a strict typed input precondition"
        ),
        PortContract(
          "metadata", PortDirection.Output,
          sequentialMetadata(
            maxDenseItems, maxSideItems, frameIdBits, metadataBits),
          frameMetadata,
          "published only after scalar counts, padding, cardinality, and optional " +
            "sentinel relation all validate; must transfer before replay"
        ),
        PortContract(
          "dense", PortDirection.Output,
          DenseSideContracts.densePayload(denseBits),
          frameData,
          "registered-memory sequential replay with exact regenerated markers, " +
            "stable under backpressure and independent of side"
        ),
        PortContract(
          "side", PortDirection.Output,
          DenseSideContracts.sidePayload(sideBits),
          beatData,
          "registered-memory sequential side replay, stable under backpressure " +
            "and independent of dense"
        ),
        PortContract(
          "error", PortDirection.Output,
          errorPayload, frameError,
          "same-transfer ProtocolViolation when a scalar-invalid record is " +
            "consumed or when final deep validation fails; no partial output leaks"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(expansion),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "dense-bits" -> denseBits.toString,
        "frame-id-bits" -> frameIdBits.toString,
        "max-dense-items" -> maxDenseItems.toString,
        "max-side-items" -> maxSideItems.toString,
        "metadata-bits" -> metadataBits.toString,
        "side-bits" -> sideBits.toString,
        "side-sentinel" -> sideSentinel.map(_.toString).getOrElse("none"),
        "use-block-ram-hint" -> useBlockRamHint.toString,
        "use-explicit-block-ram" -> useExplicitBlockRam.toString
      )
    )
  }

  def frameStoreAddressed(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int = 16,
      metadataBits: Int = 32,
      sideSentinel: Option[BigInt] = None,
      useBlockRamHint: Boolean = false,
      useExplicitBlockRam: Boolean = false
  ): ModuleContract = {
    requireAddressed(
      denseBits, sideBits, maxDenseItems, maxSideItems,
      frameIdBits, metadataBits, sideSentinel,
      useBlockRamHint, useExplicitBlockRam)
    ModuleContract(
      identity = addressedStoreIdentity,
      displayName = "Owned addressed dense/side frame store",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          frameConfig(maxDenseItems, frameIdBits, metadataBits),
          configSemantics,
          "opens one empty owner with a bounded nonzero dense count; malformed " +
            "config is consumed with a same-transfer error"
        ),
        PortContract(
          "dense_in", PortDirection.Input,
          DenseSideContracts.densePayload(denseBits),
          frameData,
          "ordered marked capture; exact needsSide cardinality and the configured " +
            "sentinel relation are validated before publication"
        ),
        PortContract(
          "side_in", PortDirection.Input,
          DenseSideContracts.sidePayload(sideBits),
          beatData,
          "independently stalled ordered capture; a missing required tail has no " +
            "timeout and excess-after-dense is rejected"
        ),
        PortContract(
          "descriptor", PortDirection.Output,
          addressedDescriptor(
            denseBits, sideBits, maxDenseItems, maxSideItems,
            frameIdBits, metadataBits, sideSentinel),
          frameMetadata,
          "one stable owner descriptor appears only after valid capture; no read " +
            "is admitted until it transfers, and the frame remains retained"
        ),
        PortContract(
          "dense_read", PortDirection.Input,
          denseReadRequest(maxDenseItems),
          readRequestSemantics,
          "one in-range dense address may be outstanding; an asserted read has " +
            "priority over release, invalid requests are consumed with no response, " +
            "and the minimum unstalled request initiation interval is two cycles"
        ),
        PortContract(
          "dense_out", PortDirection.Output,
          denseReadResponse(denseBits, maxDenseItems),
          readResponseSemantics,
          "exact stored dense item in accepted-request order after the registered " +
            "memory boundary, with address-derived markers and stall stability"
        ),
        PortContract(
          "side_read", PortDirection.Input,
          sideReadRequest(maxSideItems),
          readRequestSemantics,
          "one in-range side address may be outstanding independently; an asserted " +
            "read has priority over release, invalid requests have no response, and " +
            "the minimum unstalled request initiation interval is two cycles"
        ),
        PortContract(
          "side_out", PortDirection.Output,
          sideReadResponse(sideBits, maxSideItems),
          readResponseSemantics,
          "exact stored side item in accepted-request order after the registered " +
            "memory boundary and held stable under backpressure"
        ),
        PortContract(
          "release", PortDirection.Input,
          release(frameIdBits),
          configSemantics,
          "accepted only after descriptor transfer when both asserted requests, " +
            "memory-pending reads, and held responses clear; matching frameId " +
            "frees the owner, while a mismatch retains it"
        ),
        PortContract(
          "error", PortDirection.Output,
          errorPayload, mixedError,
          "same-transfer unbackpressured config, capture, read, or release fault; " +
            "capture faults abort unpublished state, while invalid reads and a " +
            "wrong release preserve the published owner"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "dense-bits" -> denseBits.toString,
        "frame-id-bits" -> frameIdBits.toString,
        "max-dense-items" -> maxDenseItems.toString,
        "max-side-items" -> maxSideItems.toString,
        "metadata-bits" -> metadataBits.toString,
        "side-bits" -> sideBits.toString,
        "side-sentinel" -> sideSentinel.map(_.toString).getOrElse("none"),
        "use-block-ram-hint" -> useBlockRamHint.toString,
        "use-explicit-block-ram" -> useExplicitBlockRam.toString
      )
    )
  }
}

/** Truthful whole-record graphs; retained addressed ownership needs a real client. */
object DenseSideFrameStorageInstanceGraphs {
  val writerReaderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.graph.dense-side-writer-reader"
  )
  val splitStoreReplayJoinIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.graph.dense-side-split-store-replay-join"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  def writerReader(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int = 16,
      metadataBits: Int = 32,
      captureBeforeValidation: Boolean = false
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val writer = entry(
      "writer",
      DenseSideFrameStorageContracts.frameWriter(
        denseBits, sideBits, maxDenseItems, maxSideItems,
        frameIdBits, metadataBits))
    val reader = entry(
      "reader",
      DenseSideFrameStorageContracts.frameReader(
        denseBits, sideBits, maxDenseItems, maxSideItems,
        frameIdBits, metadataBits, captureBeforeValidation))
    ModuleInstanceGraph.build(
      writerReaderIdentity,
      Vector(writer, reader),
      Vector(ModuleInstanceEdge(
        writer.identity, "out", reader.identity, "in"))
    )
  }

  def splitStoreReplayJoin(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      frameIdBits: Int = 16,
      metadataBits: Int = 32,
      captureBeforeValidation: Boolean = false
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val splitter = entry(
      "splitter", DenseSideContracts.splitter(denseBits, sideBits))
    val writer = entry(
      "writer",
      DenseSideFrameStorageContracts.frameWriter(
        denseBits, sideBits, maxDenseItems, maxSideItems,
        frameIdBits, metadataBits))
    val reader = entry(
      "reader",
      DenseSideFrameStorageContracts.frameReader(
        denseBits, sideBits, maxDenseItems, maxSideItems,
        frameIdBits, metadataBits, captureBeforeValidation))
    val joiner = entry(
      "joiner", DenseSideContracts.joiner(denseBits, sideBits))
    ModuleInstanceGraph.build(
      splitStoreReplayJoinIdentity,
      Vector(splitter, writer, reader, joiner),
      Vector(
        ModuleInstanceEdge(
          splitter.identity, "dense", writer.identity, "dense"),
        ModuleInstanceEdge(
          splitter.identity, "side", writer.identity, "side"),
        ModuleInstanceEdge(
          writer.identity, "out", reader.identity, "in"),
        ModuleInstanceEdge(
          reader.identity, "dense", joiner.identity, "dense"),
        ModuleInstanceEdge(
          reader.identity, "side", joiner.identity, "side")
      )
    )
  }
}
