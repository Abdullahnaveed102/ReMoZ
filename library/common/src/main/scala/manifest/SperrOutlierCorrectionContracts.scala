/*
 * ReMoZ | manifest | SperrOutlierCorrectionContracts
 * Strict native contracts for SPERR's PWE outlier quantize/apply boundaries.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contracts for SPERR's PWE outlier quantize/apply boundaries. */
object SperrOutlierCorrectionContracts {
  val quantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary64-outlier-quantizer-256")
  val correctorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary64-outlier-corrector-256")

  val config: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.sperr-binary64-outlier-config",
    Vector(NumericRecordField("pwe_bits", ScalarFormat.binary64)))
  val candidate: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.sperr-binary64-outlier-candidate",
    Vector(
      NumericRecordField("original_bits", ScalarFormat.binary64),
      NumericRecordField("reconstructed_bits", ScalarFormat.binary64),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))))
  val correctionRequest: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.sperr-binary64-outlier-correction-request",
    Vector(
      NumericRecordField("reconstructed_bits", ScalarFormat.binary64),
      NumericRecordField("magnitude", ScalarFormat.UInt(8)),
      NumericRecordField("nonnegative", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))))
  val coefficient: PayloadType.NumericRecord =
    SperrMidtreadQuantizationContracts.coefficient
  val samples: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary64, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  val status: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.stream-status")

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def policy(
      destination: NumericFieldReference,
      domains: Vector[ScopedNumericInputDomain],
      comparison: ComparisonPolicy): NumericOperationPolicy =
    NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
      overflow = OverflowPolicy.Reject,
      comparison = comparison,
      intermediateFormat = ScalarFormat.binary64,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(destination),
      rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("error"))),
      inputDomains = domains)

  val quantizer: ModuleContract = ModuleContract(
    identity = quantizerIdentity,
    displayName = "SPERR exact binary64 PWE outlier quantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, config, configuration,
        "one positive finite PWE locked for 256 positions"),
      PortContract("in", PortDirection.Input, candidate, frameData,
        "original and pre-correction conditioned binary64 values"),
      PortContract("out", PortDirection.Output, coefficient, frameData,
        "canonical uint8-bounded sparse sign/magnitude correction field"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "typed pulse for invalid PWE, malformed framing, nonfinite input, or range")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "sperr-v0.8.5-pwe-outlier-quantize",
      "comparison" -> "binary64-abs-difference-strictly-greater-than-pwe",
      "integer-bits" -> "8",
      "sample-count" -> "256"),
    numericOperationPolicy = Some(policy(
      NumericFieldReference("out", "magnitude"),
      Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("cfg", "pwe_bits"),
          NumericInputDomain.PositiveFiniteNonzero),
        ScopedNumericInputDomain(
          NumericFieldReference("in", "original_bits"),
          NumericInputDomain.Finite),
        ScopedNumericInputDomain(
          NumericFieldReference("in", "reconstructed_bits"),
          NumericInputDomain.Finite)),
      ComparisonPolicy.NotApplicable)))

  val corrector: ModuleContract = ModuleContract(
    identity = correctorIdentity,
    displayName = "SPERR exact binary64 inverse PWE outlier corrector",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, config, configuration,
        "the positive finite PWE recovered through q/1.5"),
      PortContract("in", PortDirection.Input, correctionRequest, frameData,
        "pre-correction value joined with one decoded uint8 correction"),
      PortContract("out", PortDirection.Output, samples, frameData,
        "one separately rounded corrected conditioned binary64 value"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "typed pulse for invalid PWE, malformed framing, or nonfinite arithmetic")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "sperr-v0.8.5-pwe-outlier-apply",
      "integer-bits" -> "8",
      "sample-count" -> "256"),
    numericOperationPolicy = Some(policy(
      NumericFieldReference("out", "samples"),
      Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("cfg", "pwe_bits"),
          NumericInputDomain.PositiveFiniteNonzero),
        ScopedNumericInputDomain(
          NumericFieldReference("in", "reconstructed_bits"),
          NumericInputDomain.Finite)),
      ComparisonPolicy.NotApplicable)))
}
