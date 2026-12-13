/*
 * ReMoZ | manifest | SperrPweCoefficientAnalyzerContracts
 * Strict native contract for SPERR's 16x16 PWE analysis/replay boundary.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contract for SPERR's 16x16 PWE analysis/replay boundary. */
object SperrPweCoefficientAnalyzerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.pwe-coefficient-analyzer-16x16")

  val pwe: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary64, lanes = 1,
    envelope = ScalarEnvelope.BareDecoupled)
  val samples: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary64, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  val metadata: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.sperr-pwe-tile-metadata",
    Vector(
      NumericRecordField("q_bits", ScalarFormat.binary64),
      NumericRecordField("integer_width_bytes", ScalarFormat.UInt(4)),
      NumericRecordField("sample_count", ScalarFormat.UInt(9))))
  val status: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.stream-status")

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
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
    signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
    overflow = OverflowPolicy.Reject,
    comparison = ComparisonPolicy.IeeePartialOrder,
    intermediateFormat = ScalarFormat.binary64,
    errorGuarantee = ErrorGuarantee.CorrectlyRounded,
    correctlyRoundedDestination = Some(
      NumericFieldReference("metadata", "q_bits")),
    rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("error"))),
    inputDomains = Vector(
      ScopedNumericInputDomain(
        NumericFieldReference("pwe", "samples"),
        NumericInputDomain.PositiveFiniteNonzero),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "samples"),
        NumericInputDomain.Finite)))

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "SPERR exact 16x16 PWE coefficient analyzer and replay",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("pwe", PortDirection.Input, pwe, configuration,
        "one positive finite binary64 maximum pointwise error bound"),
      PortContract("in", PortDirection.Input, samples, frameData,
        "exactly 256 finite transformed binary64 coefficients"),
      PortContract("metadata", PortDirection.Output, metadata, frameMetadata,
        "q=RNE(PWE*1.5), exact upstream integer width, and count 256"),
      PortContract("replay", PortDirection.Output, samples, frameData,
        "the unchanged coefficient frame emitted after metadata commits"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "typed pulse for invalid PWE, malformed framing, nonfinite data, or overflow")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "sperr-v0.8.5-pwe-q-and-width",
      "coefficient-count" -> "256",
      "coefficient-format" -> ScalarFormat.binary64.canonicalName),
    numericOperationPolicy = Some(numericPolicy))
}
