/*
 * ReMoZ | manifest | SzxFp32BlockedStreamContracts
 *
 * Strict format contract for the selected upstream SZx FP32 blocked stream.
 * - Methods: bytes, serializer, parser.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/** Strict format contract for the selected upstream SZx FP32 blocked stream. */
object SzxFp32BlockedStreamContracts {
  val serializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.szx.binary32-block128-stream-serializer"
  )
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.szx.binary32-block128-stream-parser"
  )

  val streamFormatIdentity: String =
    "modularhwcomp.format.szx-1-1-fp32-block128-serial-lp64"

  private val frameCommand = PayloadType.Record(
    "modularhwcomp.record.frame-command",
    Vector(
      RecordParameterBinding("contract-version-bits", "8"),
      RecordParameterBinding("count-bits", "64"),
      RecordParameterBinding("element-bits-field-bits", "7"),
      RecordParameterBinding("flags-bits", "8"),
      RecordParameterBinding("frame-id-bits", "16")
    )
  )
  private def frameResult(outputPorts: Int) = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", outputPorts.toString))
  )
  private val streamStatus =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyFlag =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private val configuration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val addressedData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameResultSemantics = PortSemantics(
    PortRole.Status,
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
  private val frameAbort = PortSemantics(
    PortRole.Sideband,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameBusy = PortSemantics(
    PortRole.Status,
    TransferProtocol.Combinational,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private def checked(maxFrameSamples: Int): Unit = {
    require(maxFrameSamples >= 128 && maxFrameSamples <= 4096,
      "SZx serializer frame capacity must be in [128,4096]")
    require(maxFrameSamples % 128 == 0,
      "SZx serializer capacity must be a multiple of 128")
  }

  def bytes: PayloadType.Bytes = PayloadType.Bytes(
    bytesPerBeat = 1,
    formatIdentity = Some(streamFormatIdentity)
  )

  def serializer(maxFrameSamples: Int = 4096): ModuleContract = {
    checked(maxFrameSamples)
    ModuleContract(
      identity = serializerIdentity,
      displayName = "Upstream SZx 1.1 blocked FP32 stream serializer",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          frameCommand,
          configuration,
          "one current-version command with unknown input count, known source " +
            "count in [1,maxFrameSamples], and elementBits 32"
        ),
        PortContract(
          "abort",
          PortDirection.Input,
          streamStatus,
          frameAbort,
          "one parent-owned pre-emission terminal status; discards buffered " +
            "artifacts and produces a bounded failure result without bytes"
        ),
        PortContract(
          "block",
          PortDirection.Input,
          SzxFp32PrecisionSelectorContracts.resultPayload(128),
          blockData,
          "one successful precision summary for every consecutive 128-sample " +
            "block, including the exact final partial-block count"
        ),
        PortContract(
          "residual",
          PortDirection.Input,
          SzxFp32ResidualDecoderContracts.fragmentPayload(128),
          addressedData,
          "one canonical fragment for every position of every nonconstant " +
            "block, in block and position order"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          bytes,
          frameData,
          "exact upstream SZx 1.1 serial blocked stream: version, block size, " +
            "big-endian LP64 constant count, MSB-first state map, constant " +
            "medians, then required length, median, leading map, and residual " +
            "bytes for each nonconstant block"
        ),
        PortContract(
          "result",
          PortDirection.Output,
          frameResult(1),
          frameResultSemantics,
          "one stable terminal result after the final byte or a pre-output " +
            "validation failure; outputBytes is the exact transferred extent"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          streamStatus,
          frameError,
          "one-shot UnsupportedConfig, ProtocolViolation, or InternalError"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyFlag,
          frameBusy,
          "high from accepted configuration through terminal-result transfer"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(parserIdentity),
      reuseScope = ReuseScope.FormatBoundary("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "block-size" -> "128",
        "max-frame-samples" -> maxFrameSamples.toString,
        "scalar-format" -> "ieee-binary32",
        "size-t-bytes" -> "8",
        "stream-mode" -> "non-random-access"
      ),
      numericOperationPolicy = None
    )
  }
  def parser(maxFrameSamples: Int = 4096): ModuleContract = {
    checked(maxFrameSamples)
    ModuleContract(
      identity = parserIdentity,
      displayName = "Upstream SZx 1.1 blocked FP32 stream parser",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          frameCommand,
          configuration,
          "one current-version command with known source count in " +
            "[1,maxFrameSamples], optional exact compressed input count, " +
            "elementBits 32, and flags zero"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          bytes,
          frameData,
          "one complete exact upstream SZx 1.1 serial blocked stream with " +
            "nBytes one and exact start/end markers"
        ),
        PortContract(
          "block",
          PortDirection.Output,
          SzxFp32PrecisionSelectorContracts.resultPayload(128),
          blockData,
          "one validated precision summary per block, replayed in original " +
            "block order after complete-frame validation"
        ),
        PortContract(
          "residual",
          PortDirection.Output,
          SzxFp32ResidualDecoderContracts.fragmentPayload(128),
          addressedData,
          "one canonical fragment per sample of each nonconstant block, " +
            "replayed immediately after that block summary"
        ),
        PortContract(
          "result",
          PortDirection.Output,
          frameResult(2),
          frameResultSemantics,
          "one stable terminal result after every validated artifact has " +
            "transferred, or after an atomic pre-output parse failure"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          streamStatus,
          frameError,
          "one-shot UnsupportedConfig, ProtocolViolation, CapacityExceeded, " +
            "LengthMismatch, or MalformedStream"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyFlag,
          frameBusy,
          "high from accepted configuration through terminal-result transfer"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(serializerIdentity),
      reuseScope = ReuseScope.FormatBoundary("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "block-size" -> "128",
        "max-frame-samples" -> maxFrameSamples.toString,
        "scalar-format" -> "ieee-binary32",
        "size-t-bytes" -> "8",
        "stream-mode" -> "non-random-access"
      ),
      numericOperationPolicy = None
    )
  }
}
