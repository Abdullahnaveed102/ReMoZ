/*
 * ReMoZ | manifest | PositionFlagBitmapContracts
 *
 * Native schema-1.7 contracts for the generic position-flag bitmap pair.
 * - Methods: config, packer, parser.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native schema-1.7 contracts for the generic position-flag bitmap pair.
  *
  * The Boolean has intentionally unspecified meaning.  These modules define
  * only ordered position association, LSB-first byte packing, framing, and
  * terminal-zero padding; compressor-specific bypass or presence semantics
  * remain in the surrounding composition.
  */
object PositionFlagBitmapContracts {
  val packerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.position-flag-bitmap-packer"
  )
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.position-flag-bitmap-parser"
  )

  val configSchema: String =
    "modularhwcomp.record.position-flag-bitmap-config"
  val flagSchema: String =
    "modularhwcomp.record.position-flag-beat"
  val formatIdentity: String =
    "modularhwcomp.format.position-flag-bitmap-lsb-first"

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
  private val frameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.Combinational,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")
  val bytes: PayloadType.Bytes = PayloadType.Bytes(
    bytesPerBeat = 1,
    formatIdentity = Some(formatIdentity)
  )

  private def checkedCapacity(maxPositions: Int): Int = {
    require(
      maxPositions >= 1 && maxPositions <= 4096,
      "position-flag bitmap capacity must be in [1, 4096]"
    )
    maxPositions
  }

  private def countBits(maxPositions: Int): Int = {
    checkedCapacity(maxPositions)
    Integer.SIZE - Integer.numberOfLeadingZeros(maxPositions)
  }

  def config(maxPositions: Int): PayloadType.Record = {
    checkedCapacity(maxPositions)
    PayloadType.Record(
      configSchema,
      Vector(
        RecordParameterBinding(
          "count-bits", countBits(maxPositions).toString),
        RecordParameterBinding(
          "count-domain", s"one-through-$maxPositions"),
        RecordParameterBinding(
          "field-00", s"position-count-uint${countBits(maxPositions)}"),
        RecordParameterBinding(
          "max-positions", maxPositions.toString)
      ).sortBy(_.name)
    )
  }

  val flags: PayloadType.Record = PayloadType.Record(
    flagSchema,
    Vector(
      RecordParameterBinding("field-00", "flag-uint1"),
      RecordParameterBinding("field-01", "frame-start-uint1"),
      RecordParameterBinding("field-02", "frame-end-uint1"),
      RecordParameterBinding("flag-meaning", "caller-defined"),
      RecordParameterBinding("ordering", "implicit-position-order")
    ).sortBy(_.name)
  )

  private def parameters(
      maxPositions: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "bitmap-bit-order" -> "lsb-position-first",
      "max-positions" -> checkedCapacity(maxPositions).toString,
      "terminal-padding" -> "zero-high-bits"
    )

  /** Exact position-ordered Boolean-to-byte transform. */
  def packer(maxPositions: Int = 64): ModuleContract = {
    checkedCapacity(maxPositions)
    ModuleContract(
      identity = packerIdentity,
      displayName = "Position-flag LSB bitmap packer",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          config(maxPositions),
          configSemantics,
          "one nonempty position count in [1,maxPositions]; an invalid " +
            "accepted count reports UnsupportedConfig, consumes no flag, and " +
            "returns to the configuration boundary"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          flags,
          frameData,
          "exactly cfg.positionCount ordered Boolean transfers; frameStart is " +
            "asserted only on position zero and frameEnd only on the final " +
            "position; the Boolean's interpretation is caller-defined"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          bytes,
          frameData,
          "exactly ceil(positionCount/8) scalar bytes in LSB-position-first " +
            "order; position p is bit p%8 of byte p/8, high bits of the final " +
            "partial byte are zero, and the byte plus markers remain stable " +
            "under backpressure"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "next-cycle one-shot UnsupportedConfig or ProtocolViolation; a " +
            "marker-invalid flag contributes no byte, partial local state is " +
            "discarded, and earlier transferred bytes cannot be retracted"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          frameStatus,
          "high from a supported configuration through acceptance of the " +
            "terminal output byte; low only at a clean configuration boundary"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(parserIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(maxPositions),
      numericOperationPolicy = None
    )
  }

  /** Strict byte-to-position inverse under an identical authoritative count. */
  def parser(maxPositions: Int = 64): ModuleContract = {
    checkedCapacity(maxPositions)
    ModuleContract(
      identity = parserIdentity,
      displayName = "Position-flag LSB bitmap parser",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          config(maxPositions),
          configSemantics,
          "the same authoritative nonempty position count used by the paired " +
            "packer; an invalid accepted count reports UnsupportedConfig and " +
            "consumes no byte"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          bytes,
          frameData,
          "exactly ceil(positionCount/8) scalar bytes with nBytes one, start " +
            "only on byte zero, end only on the final byte, and zero high " +
            "padding above the final configured position"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          flags,
          frameData,
          "exactly cfg.positionCount ordered Boolean transfers reconstructed " +
            "from LSB-position-first bytes; first/final flag markers are " +
            "regenerated and output remains stable under backpressure"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "next-cycle one-shot UnsupportedConfig or MalformedStream for an " +
            "invalid count, byte width, marker, or terminal padding; the " +
            "malformed byte emits no flag and local state returns to cfg"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          frameStatus,
          "high while awaiting bytes or retaining a byte for flag replay; low " +
            "only after the final flag transfers or an error resets the frame"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(8),
      inverse = Some(packerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(maxPositions),
      numericOperationPolicy = None
    )
  }
}
