/*
 * ReMoZ | manifest | StructuralContracts
 *
 * Native typed contract for the payload-polymorphic ElasticBuffer RTL.
 * - Methods: buffer, fork, passThrough.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

import java.nio.charset.StandardCharsets

/** Native typed contract for the payload-polymorphic ElasticBuffer RTL. */
object ElasticBufferContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.elastic-buffer"
  )

  /** Exact, reversible ASCII identity for every supported typed payload shape. */
  private[manifest] def payloadParameterValue(payload: PayloadType): String = {
    val descriptor = payload match {
      case PayloadType.Scalar(format, lanes, envelope) =>
        s"scalar|${format.canonicalName}|$lanes|${envelope.id}"
      case PayloadType.Bytes(bytesPerBeat, formatIdentity) =>
        s"bytes|$bytesPerBeat|${formatIdentity.getOrElse("unformatted")}"
      case PayloadType.Bits(bitsPerBeat, order) =>
        s"bits|$bitsPerBeat|${order.id}"
      case PayloadType.Block(element, maxElements) =>
        s"block|${element.canonicalName}|$maxElements"
      case PayloadType.BlockSample(element, maxElements) =>
        s"block-sample|${element.canonicalName}|$maxElements"
      case PayloadType.ScalarBlockRecord(
            schemaIdentity,
            element,
            maxElements,
            parameters
          ) =>
        val shape = parameters.map(p => s"${p.name}=${p.value}").mkString(",")
        s"scalar-block-record|$schemaIdentity|${element.canonicalName}|$maxElements|$shape"
      case PayloadType.NumericBlockRecord(
            schemaIdentity,
            element,
            maxElements,
            parameters
          ) =>
        val shape = parameters.map(p => s"${p.name}=${p.value}").mkString(",")
        s"numeric-block-record|$schemaIdentity|${element.canonicalName}|$maxElements|$shape"
      case PayloadType.Record(schemaIdentity, parameters) =>
        val shape = parameters.map(p => s"${p.name}=${p.value}").mkString(",")
        s"record|$schemaIdentity|$shape"
      case PayloadType.NumericRecord(schemaIdentity, fields) =>
        val shape = fields.map(f => s"${f.name}=${f.format.canonicalName}").mkString(",")
        s"numeric-record|$schemaIdentity|$shape"
      case PayloadType.FramedNumericRecord(schemaIdentity, lane, lanes, frame, parameters) =>
        val laneShape =
          lane.map(f => s"${f.name}=${f.format.canonicalName}").mkString(",")
        val frameShape =
          frame.map(f => s"${f.name}=${f.format.canonicalName}").mkString(",")
        val shape = parameters.map(p => s"${p.name}=${p.value}").mkString(",")
        s"framed-numeric-record|$schemaIdentity|$lanes|lane:$laneShape|frame:$frameShape|$shape"
      case PayloadType.Legacy(_) =>
        throw new IllegalArgumentException("legacy payloads have no native identity")
    }
    "hex-" + descriptor.getBytes(StandardCharsets.UTF_8).iterator
      .map(byte => f"${byte & 0xff}%02x").mkString
  }

  private[manifest] def profileFor(boundary: BoundarySemantics): InterfaceProfile =
    boundary match {
      case BoundarySemantics.Beat  => InterfaceProfile.BeatTransform
      case BoundarySemantics.Block => InterfaceProfile.BlockTransform
      case BoundarySemantics.Frame => InterfaceProfile.FrameTransform
      case other =>
        throw new IllegalArgumentException(
          "ElasticBuffer does not implement the " + other.id + " boundary protocol"
        )
    }

  /**
    * Describes one elaborated buffer without changing its payload or protocol.
    * Entries and ready isolation affect storage/timing only; the port payload
    * remains exactly the contributor-supplied typed payload.
    */
  def buffer(
      payload: PayloadType,
      boundary: BoundarySemantics = BoundarySemantics.Beat,
      entries: Int = 2,
      isolateReady: Boolean = false
  ): ModuleContract = {
    require(entries >= 1, "ElasticBuffer entries must be positive")
    require(
      !payload.isInstanceOf[PayloadType.Legacy],
      "native ElasticBuffer contracts require an exact typed payload"
    )
    require(
      !isolateReady || entries >= 2,
      "ready isolation requires at least two entries"
    )
    val semantics = PortSemantics(
      role = PortRole.Data,
      transfer = TransferProtocol.ReadyValid,
      boundary = boundary,
      ordering = OrderingSemantics.InOrder
    )
    val readyDescription = if (isolateReady) "ready-isolated" else "pipelined-ready"

    ModuleContract(
      identity = identity,
      displayName = "Elastic buffer (" + entries + " entries, " + readyDescription + ")",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = profileFor(boundary),
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = payload,
          semantics = semantics,
          description = "payload accepted into registered Decoupled storage"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = payload,
          semantics = semantics,
          description = "the identical payload, held stable under backpressure"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = Some(identity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "boundary" -> boundary.id,
        "entries" -> entries.toString,
        "isolate-ready" -> isolateReady.toString,
        "payload" -> payloadParameterValue(payload)
      )
    )
  }
}

/**
  * Native typed contract for the one-reservation, two-sink atomic fork.
  *
  * The fork is a storage/ownership primitive rather than a combinational wire:
  * one accepted payload is retained until each branch accepts it exactly once.
  */
object DecoupledFork2Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.decoupled-fork2"
  )

  def fork(
      payload: PayloadType,
      boundary: BoundarySemantics = BoundarySemantics.Beat
  ): ModuleContract = {
    require(
      !payload.isInstanceOf[PayloadType.Legacy],
      "native DecoupledFork2 contracts require an exact typed payload"
    )
    val semantics = PortSemantics(
      role = PortRole.Data,
      transfer = TransferProtocol.ReadyValid,
      boundary = boundary,
      ordering = OrderingSemantics.InOrder
    )

    ModuleContract(
      identity = identity,
      displayName = "Atomic two-sink Decoupled fork",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = ElasticBufferContracts.profileFor(boundary),
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = payload,
          semantics = semantics,
          description =
            "payload accepted only while the one-entry branch reservation is empty"
        ),
        PortContract(
          name = "first",
          direction = PortDirection.Output,
          payload = payload,
          semantics = semantics,
          description =
            "the exact accepted payload, held until this branch accepts it once"
        ),
        PortContract(
          name = "second",
          direction = PortDirection.Output,
          payload = payload,
          semantics = semantics,
          description =
            "the exact accepted payload, independently held until this branch accepts it once"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(2),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "boundary" -> boundary.id,
        "payload" -> ElasticBufferContracts.payloadParameterValue(payload)
      )
    )
  }
}

/** Native contract for the configured byte-frame reference adapter. */
object FramePassThroughContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.frame-pass-through"
  )

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val frameResult = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private def command(busBytes: Int): PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.frame-command",
    Vector(
      RecordParameterBinding("bus-bytes", busBytes.toString),
      RecordParameterBinding("contract-version-bits", "8"),
      RecordParameterBinding("count-bits", "64"),
      RecordParameterBinding("element-bits-field-bits", "7"),
      RecordParameterBinding("flags-bits", "8"),
      RecordParameterBinding("frame-id-bits", "16")
    )
  )

  private val result = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1"))
  )

  /**
    * Describes one elaborated FramePassThrough without erasing byte grammar.
    *
    * The module transfers every accepted ByteBeat unchanged, checks frame
    * markers and a known input byte count, supports marker-terminated unknown
    * counts, and retains one terminal result under backpressure. A known empty
    * command completes without consuming or producing a data beat.
    */
  def passThrough(
      busBytes: Int = 4,
      moduleId: Int = 1,
      formatIdentity: Option[String] = None
  ): ModuleContract = {
    require(busBytes >= 1, "FramePassThrough busBytes must be positive")
    require(
      moduleId >= 0 && moduleId < (1 << 16),
      "FramePassThrough moduleId must fit UInt16"
    )
    val bytes = PayloadType.Bytes(busBytes, formatIdentity)

    ModuleContract(
      identity = identity,
      displayName = "Configured byte-frame pass-through",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          command(busBytes),
          frameConfiguration,
          "one current-version FrameCommand; inputItemCount may be known or " +
            "unknown, while source count, elementBits, signedData, and flags " +
            "are accepted but do not alter byte transport"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          bytes,
          frameData,
          "one ordered ByteBeat with one through busBytes active low lanes; " +
            "frameStart marks exactly the first byte transfer and frameEnd the last"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          bytes,
          frameData,
          "the exact accepted ByteBeat, including data, nBytes, and both markers, " +
            "held by the upstream Decoupled source while this output is stalled"
        ),
        PortContract(
          "result",
          PortDirection.Output,
          result,
          frameResult,
          "one stable terminal success result with the configured moduleId and " +
            "equal inputItems, outputItems(0), and outputBytes(0); a known empty " +
            "frame reports zero counts and blockCount zero"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(identity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "bus-bytes" -> busBytes.toString,
        "format-identity" -> formatIdentity.getOrElse("unformatted"),
        "module-id" -> moduleId.toString
      )
    )
  }
}

/** Native contracts for the canonical scalar-frame/block orchestration trio. */
object BlockOrchestrationContracts {
  val schedulerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.blocking.block-scheduler"
  )
  val collectorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.blocking.block-collector"
  )
  val expanderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.blocking.block-expander"
  )

  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )
  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )
  private val configuration = PortSemantics(
    role = PortRole.Configuration,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Configuration,
    ordering = OrderingSemantics.InOrder
  )

  private def requireParameters(format: ScalarFormat, maxBlockSize: Int): Unit = {
    require(format != null, "sample format cannot be null")
    require(maxBlockSize >= 1, "maximum block size must be positive")
  }

  private def blockSizeBits(maxBlockSize: Int): Int =
    Integer.SIZE - Integer.numberOfLeadingZeros(maxBlockSize)

  private def configPayload(maxBlockSize: Int): PayloadType.Record =
    PayloadType.Record(
      "modularhwcomp.record.block-config",
      Vector(
        RecordParameterBinding("block-size-bits", blockSizeBits(maxBlockSize).toString),
        RecordParameterBinding("frame-id-bits", "16"),
        RecordParameterBinding("max-block-size", maxBlockSize.toString)
      )
    )

  /** Adds canonical block markers and indices to one-lane framed samples. */
  def scheduler(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    requireParameters(format, maxBlockSize)
    ModuleContract(
      identity = schedulerIdentity,
      displayName = "Block scheduler",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BlockScheduling,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          name = "cfg",
          direction = PortDirection.Input,
          payload = configPayload(maxBlockSize),
          semantics = configuration,
          description = "16-bit frame identity and bounded runtime block size"
        ),
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Scalar(
            format,
            lanes = 1,
            envelope = ScalarEnvelope.FramedSampleBeat
          ),
          semantics = frameData,
          description = "one exact stored scalar pattern with frame markers"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.BlockSample(format, maxBlockSize),
          semantics = blockData,
          description =
            "stored scalar pattern plus fixed-width frame/block identity and boundary fields"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> format.canonicalName,
        "max-block-size" -> maxBlockSize.toString
      )
    )
  }

  /** Collects annotated scalar transfers into one bounded canonical block. */
  def collector(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    requireParameters(format, maxBlockSize)
    ModuleContract(
      identity = collectorIdentity,
      displayName = "Block collector",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BlockScheduling,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.BlockSample(format, maxBlockSize),
          semantics = blockData,
          description = "one stored scalar pattern with canonical block annotations"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.Block(format, maxBlockSize),
          semantics = blockData,
          description =
            "bounded sample vector with frame ID, block index, item count, and last-block tag"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> format.canonicalName,
        "max-block-size" -> maxBlockSize.toString
      )
    )
  }

  /** Emits exactly the valid lanes of one bounded canonical block. */
  def expander(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    requireParameters(format, maxBlockSize)
    ModuleContract(
      identity = expanderIdentity,
      displayName = "Block expander",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BlockScheduling,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Block(format, maxBlockSize),
          semantics = blockData,
          description =
            "bounded sample vector with frame ID, block index, item count, and last-block tag"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.Scalar(
            format,
            lanes = 1,
            envelope = ScalarEnvelope.FramedSampleBeat
          ),
          semantics = frameData,
          description = "one exact stored scalar pattern; padded lanes are suppressed"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(maxBlockSize),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> format.canonicalName,
        "max-block-size" -> maxBlockSize.toString
      )
    )
  }
}
