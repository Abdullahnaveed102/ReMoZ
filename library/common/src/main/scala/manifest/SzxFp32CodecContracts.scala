/*
 * ReMoZ | manifest | SzxFp32CodecContracts
 *
 * Strict complete-codec contracts for the selected upstream SZx FP32 profile.
 * - Methods: compressor, decompressor, roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict complete-codec contracts for the selected upstream SZx FP32 profile. */
object SzxFp32CodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.szx.binary32-block128-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.szx.binary32-block128-decompressor")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx-binary32-block128-roundtrip")

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameResult = PortSemantics(
    PortRole.Status, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameError = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameBusy = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private val sample = PayloadType.Scalar(
    ScalarFormat.binary32, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  private val compressorConfig = PayloadType.Record(
    "modularhwcomp.record.szx-binary32-codec-config",
    Vector(
      RecordParameterBinding("error-bound-format", "ieee-binary32"),
      RecordParameterBinding("frame-command", "v1")))
  private val frameCommand = PayloadType.Record(
    "modularhwcomp.record.frame-command",
    Vector(
      RecordParameterBinding("contract-version-bits", "8"),
      RecordParameterBinding("count-bits", "64"),
      RecordParameterBinding("element-bits-field-bits", "7"),
      RecordParameterBinding("flags-bits", "8"),
      RecordParameterBinding("frame-id-bits", "16")))
  private val result = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1")))
  private val status = PayloadType.Record(
    "modularhwcomp.record.stream-status")
  private val busy = PayloadType.Record(
    "modularhwcomp.record.busy-flag")

  private def checked(maxFrameSamples: Int, moduleId: Int): Unit = {
    require(maxFrameSamples >= 128 && maxFrameSamples <= 4096 &&
      maxFrameSamples % 128 == 0,
      "SZx FP32 codec capacity must be a 128-sample multiple in [128,4096]")
    require(moduleId >= 0 && moduleId < (1 << 16),
      "SZx FP32 codec moduleId must fit UInt16")
  }

  private def parameters(
      maxFrameSamples: Int,
      moduleId: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "block-size" -> "128",
      "max-frame-samples" -> maxFrameSamples.toString,
      "module-id" -> moduleId.toString,
      "scalar-format" -> ScalarFormat.binary32.canonicalName,
      "stream-format" ->
        SzxFp32BlockedStreamContracts.streamFormatIdentity)

  def compressor(
      maxFrameSamples: Int = 4096,
      moduleId: Int = 0x535a
  ): ModuleContract = {
    checked(maxFrameSamples, moduleId)
    ModuleContract(
      identity = compressorIdentity,
      displayName = "Complete upstream SZx 1.1 binary32 compressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input, compressorConfig,
          configuration,
          "one exact nonempty source extent in [1,maxFrameSamples], " +
            "binary32 element width, flags zero, and positive finite binary32 " +
            "absolute error bound"),
        PortContract("in", PortDirection.Input, sample, frameData,
          "exactly the configured number of finite binary32 stored patterns, " +
            "one active lane per beat with exact outer frame markers"),
        PortContract("out", PortDirection.Output,
          SzxFp32BlockedStreamContracts.bytes, frameData,
          "exact selected upstream SZx 1.1 block-128 serial LP64 byte stream " +
            "for accepted frames; output is withheld until every final stored " +
            "word passes the exact configured absolute-error proof"),
        PortContract("result", PortDirection.Output, result, frameResult,
          "one stable terminal result with exact accepted-sample, byte, and " +
            "block accounting; ErrorBoundViolation rejects the whole buffered " +
            "frame before any byte is exposed"),
        PortContract("error", PortDirection.Output, status, frameError,
          "one-shot child or protocol diagnostic; terminal result is authoritative"),
        PortContract("busy", PortDirection.Output, busy, frameBusy,
          "high from accepted command through terminal-result transfer")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound(
        "upstream SZx selected-profile absolute error bound supplied by cfg.errorBoundBits"),
      maxOutputPerInput = None,
      inverse = Some(decompressorIdentity),
      reuseScope = ReuseScope.FormatBoundary("szx"),
      elaborationParameters = parameters(maxFrameSamples, moduleId),
      numericOperationPolicy = None)
  }

  def decompressor(
      maxFrameSamples: Int = 4096,
      moduleId: Int = 0x535b
  ): ModuleContract = {
    checked(maxFrameSamples, moduleId)
    ModuleContract(
      identity = decompressorIdentity,
      displayName = "Complete upstream SZx 1.1 binary32 decompressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input, frameCommand, configuration,
          "known original source extent in [1,maxFrameSamples], optional exact " +
            "compressed byte count, binary32 element width, and flags zero"),
        PortContract("in", PortDirection.Input,
          SzxFp32BlockedStreamContracts.bytes, frameData,
          "one complete selected upstream SZx 1.1 block-128 serial LP64 stream"),
        PortContract("out", PortDirection.Output, sample, frameData,
          "one reconstructed binary32 stored pattern per beat in source order " +
            "with exact rederived frame markers"),
        PortContract("result", PortDirection.Output, result, frameResult,
          "one stable terminal result with exact input-byte and output-sample accounting"),
        PortContract("error", PortDirection.Output, status, frameError,
          "one-shot parser or arithmetic diagnostic; terminal result is authoritative"),
        PortContract("busy", PortDirection.Output, busy, frameBusy,
          "high from accepted command through terminal-result transfer")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(compressorIdentity),
      reuseScope = ReuseScope.FormatBoundary("szx"),
      elaborationParameters = parameters(maxFrameSamples, moduleId),
      numericOperationPolicy = None)
  }

  def roundTrip(
      maxFrameSamples: Int = 4096
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val encoderContract = compressor(maxFrameSamples)
    val decoderContract = decompressor(maxFrameSamples)
    val encoder = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("compressor", encoderContract),
      encoderContract)
    val decoder = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("decompressor", decoderContract),
      decoderContract)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(encoder, decoder),
      Vector(ModuleInstanceEdge(
        encoder.identity, "out", decoder.identity, "in")))
  }
}
