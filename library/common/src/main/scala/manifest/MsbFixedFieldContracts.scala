/*
 * ReMoZ | manifest | MsbFixedFieldContracts
 *
 * Strict native contracts for the generic MSB-first fixed-field byte pair.
 * - Methods: config, field, bytes.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contracts for the generic MSB-first fixed-field byte pair. */
object MsbFixedFieldContracts {
  val packerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.msb-fixed-field-packer"
  )
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.msb-fixed-field-parser"
  )

  private val supportedWidths = Set(1, 2, 4, 8)
  private def checked(fieldWidth: Int, maxFields: Int): Unit = {
    require(supportedWidths.contains(fieldWidth),
      "MSB fixed-field width must be one of 1, 2, 4, or 8 bits")
    require(maxFields >= 1 && maxFields <= 4096,
      "MSB fixed-field capacity must be in [1, 4096]")
  }
  private def countBits(maxFields: Int): Int =
    Integer.SIZE - Integer.numberOfLeadingZeros(maxFields)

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

  def config(maxFields: Int): PayloadType.NumericRecord = {
    checked(1, maxFields)
    val payload = PayloadType.NumericRecord(
      s"modularhwcomp.record.msb-fixed-field-config-$maxFields",
      Vector(
        NumericRecordField("field_count",
          ScalarFormat.UInt(countBits(maxFields)))
      )
    )
    payload
  }

  def field(fieldWidth: Int): PayloadType.NumericRecord = {
    require(supportedWidths.contains(fieldWidth))
    PayloadType.NumericRecord(
      s"modularhwcomp.record.msb-fixed-field-beat-$fieldWidth",
      Vector(
        NumericRecordField("value", ScalarFormat.UInt(fieldWidth)),
        NumericRecordField("frame_start", ScalarFormat.UInt(1)),
        NumericRecordField("frame_end", ScalarFormat.UInt(1))
      )
    )
  }

  def bytes(fieldWidth: Int): PayloadType.Bytes = {
    require(supportedWidths.contains(fieldWidth))
    PayloadType.Bytes(
      bytesPerBeat = 1,
      formatIdentity = Some(
        s"modularhwcomp.format.msb-fixed-field-w$fieldWidth")
    )
  }

  private def parameters(
      fieldWidth: Int,
      maxFields: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "field-order" -> "source-order",
      "field-width" -> fieldWidth.toString,
      "first-field-slot" -> "most-significant",
      "max-fields" -> maxFields.toString,
      "terminal-padding" -> "zero-low-bits"
    )

  def packer(fieldWidth: Int, maxFields: Int): ModuleContract = {
    checked(fieldWidth, maxFields)
    val fieldsPerByte = 8 / fieldWidth
    ModuleContract(
      identity = packerIdentity,
      displayName = "MSB-first fixed-field byte packer",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          config(maxFields),
          configSemantics,
          "one authoritative field_count in [1,maxFields]"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          field(fieldWidth),
          frameData,
          "exactly field_count unsigned fields in source order; start is " +
            "asserted only on field zero and end only on the final field"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          bytes(fieldWidth),
          frameData,
          s"exactly ceil(field_count/$fieldsPerByte) scalar bytes; the first " +
            "field occupies the most-significant slot, subsequent fields " +
            "descend toward the least-significant slot, and unused low bits " +
            "in the terminal byte are canonical zero"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "one-shot UnsupportedConfig or ProtocolViolation; a marker-invalid " +
            "field contributes no output and clears local partial state"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          frameStatus,
          "high from a supported configuration through terminal byte transfer"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(parserIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(fieldWidth, maxFields),
      numericOperationPolicy = None
    )
  }

  def parser(fieldWidth: Int, maxFields: Int): ModuleContract = {
    checked(fieldWidth, maxFields)
    val fieldsPerByte = 8 / fieldWidth
    ModuleContract(
      identity = parserIdentity,
      displayName = "MSB-first fixed-field byte parser",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          config(maxFields),
          configSemantics,
          "the same authoritative field_count supplied to the paired packer"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          bytes(fieldWidth),
          frameData,
          s"exactly ceil(field_count/$fieldsPerByte) scalar bytes with exact " +
            "markers, nBytes one, and canonical-zero terminal low padding"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          field(fieldWidth),
          frameData,
          "exactly field_count original unsigned fields in source order with " +
            "first/final markers regenerated and stable under backpressure"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "one-shot UnsupportedConfig or MalformedStream; an invalid byte " +
            "emits no field and clears the partial transaction"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          frameStatus,
          "high while configured or retaining a byte for field replay"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(fieldsPerByte),
      inverse = Some(packerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(fieldWidth, maxFields),
      numericOperationPolicy = None
    )
  }
}
