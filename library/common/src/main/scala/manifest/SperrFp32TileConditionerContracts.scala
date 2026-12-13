/*
 * ReMoZ | manifest | SperrFp32TileConditionerContracts
 * Strict native contract for the selected SPERR 16x16 FP32 conditioner.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contract for the selected SPERR 16x16 FP32 conditioner. */
object SperrFp32TileConditionerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary32-tile16x16-conditioner")

  val source: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary32, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  val conditioned: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary64, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  val summary: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.sperr-binary32-tile-conditioner-summary",
    Vector(
      NumericRecordField("is_constant", ScalarFormat.UInt(1)),
      NumericRecordField("mean_or_constant_bits", ScalarFormat.binary64),
      NumericRecordField("sample_count", ScalarFormat.UInt(9)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))))
  val status: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.stream-status")


  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private val numericPolicy = NumericOperationPolicy(
    rounding = RoundingMode.NearestTiesEven,
    nan = NaNPolicy.Reject,
    infinity = InfinityPolicy.Reject,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.ToInfinity,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.binary64,
    errorGuarantee = ErrorGuarantee.CorrectlyRounded,
    rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("error"))),
    correctlyRoundedDestination = Some(
      NumericFieldReference("summary", "mean_or_constant_bits")))


  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "SPERR binary32 16x16 tile conditioner",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, source, frameData,
        "exactly 256 finite IEEE binary32 stored patterns, one active lane per " +
          "beat, with exact first and last sample frame markers"),
      PortContract(
        "summary", PortDirection.Output, summary, frameMetadata,
        "one retained record containing constant classification, the first " +
          "widened value for constant tiles or the ordered binary64 mean for " +
          "nonconstant tiles, sample count 256, and conditioning flags"),
      PortContract(
        "out", PortDirection.Output, conditioned, frameData,
        "zero beats for a constant tile; otherwise exactly 256 binary64 " +
          "samples computed by separately rounded source-minus-mean operations"),
      PortContract(
        "error", PortDirection.Output, status, frameStatus,
        "one-cycle ProtocolViolation when an invalid lane count, marker, NaN, " +
          "or infinity is consumed; the partial tile is aborted and emits no data")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "arithmetic-order" -> "ordered-sum-divide256-separate-subtract",
      "source-format" -> ScalarFormat.binary32.canonicalName,
      "tile-height" -> "16",
      "tile-width" -> "16",
      "working-format" -> ScalarFormat.binary64.canonicalName),
    numericOperationPolicy = Some(numericPolicy))
}
