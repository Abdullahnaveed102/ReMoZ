/*
 * ReMoZ | manifest | FixedInt32TransportContracts
 *
 * Native contracts for the commanded fixed-count Int32 bit-pattern boundary.
 * - Methods: serializer, parser.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contracts for the commanded fixed-count Int32 bit-pattern boundary. */
object FixedInt32TransportContracts {
  val serializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.fixed-int32-little-endian-serializer"
  )
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.fixed-int32-little-endian-parser"
  )

  val bitPatternFormat: ScalarFormat.Opaque = ScalarFormat.Opaque(
    32,
    "modularhwcomp.scalar.int32-bit-pattern"
  )
  val byteFormatIdentity: String =
    "modularhwcomp.format.fixed-int32-little-endian"

  private val configuration = PortSemantics(
    role = PortRole.Configuration,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Configuration,
    ordering = OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )
  private val busyStatus = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.Combinational,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )
  private val errorStatus = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ValidPulse,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )

  private def configPort(
      direction: PortDirection,
      maxItems: Int,
      frameIdBits: Int
  ): PortContract = PortContract(
    name = "cfg",
    direction = direction,
    payload = PayloadType.Record(
      "modularhwcomp.record.fixed-int32-byte-frame-config",
      Vector(
        RecordParameterBinding("frame-id-bits", frameIdBits.toString),
        RecordParameterBinding("max-items", maxItems.toString)
      )
    ),
    semantics = configuration,
    description = "commanded item count and frame identifier"
  )

  private def statusPorts(errorDescription: String): Vector[PortContract] = Vector(
    PortContract(
      name = "busy",
      direction = PortDirection.Output,
      payload = PayloadType.Record("modularhwcomp.record.busy-flag"),
      semantics = busyStatus,
      description = "high while a commanded frame is active or reserved"
    ),
    PortContract(
      name = "error",
      direction = PortDirection.Output,
      payload = PayloadType.Record("modularhwcomp.record.stream-status"),
      semantics = errorStatus,
      description = errorDescription
    )
  )

  def serializer(
      maxItems: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    require(maxItems >= 1, "maxItems must be positive")
    require(frameIdBits >= 1, "frameIdBits must be positive")
    ModuleContract(
      identity = serializerIdentity,
      displayName = "Fixed-count Int32 little-endian serializer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        configPort(PortDirection.Input, maxItems, frameIdBits),
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Scalar(
            bitPatternFormat,
            envelope = ScalarEnvelope.BareDecoupled
          ),
          semantics = frameData,
          description = "exact 32-bit patterns; no signedness or arithmetic implied"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.Bytes(1, Some(byteFormatIdentity)),
          semantics = frameData,
          description = "four little-endian bytes for every accepted bit pattern"
        )
      ) ++ statusPorts("one-cycle unsupported item-count configuration error"),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(4),
      inverse = Some(parserIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-items" -> maxItems.toString
      )
    )
  }

  def parser(
      maxItems: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    require(maxItems >= 1, "maxItems must be positive")
    require(frameIdBits >= 1, "frameIdBits must be positive")
    ModuleContract(
      identity = parserIdentity,
      displayName = "Fixed-count Int32 little-endian parser",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        configPort(PortDirection.Input, maxItems, frameIdBits),
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Bytes(1, Some(byteFormatIdentity)),
          semantics = frameData,
          description = "exactly four little-endian bytes per configured item"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.Scalar(
            bitPatternFormat,
            envelope = ScalarEnvelope.BareDecoupled
          ),
          semantics = frameData,
          description = "reconstructed exact 32-bit pattern"
        )
      ) ++ statusPorts("one-cycle unsupported item-count or malformed byte-frame error"),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(serializerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-items" -> maxItems.toString
      )
    )
  }
}
