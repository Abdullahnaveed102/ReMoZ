/*
 * ReMoZ | manifest | SperrMidtreadQuantizationContracts
 *
 * Strict reciprocal contracts for SPERR v0.8.5 mid-tread quantization.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict reciprocal contracts for SPERR v0.8.5 mid-tread quantization. */
object SperrMidtreadQuantizationContracts {
  val quantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary64-midtread-quantizer")
  val dequantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary64-midtread-dequantizer")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sperr-binary64-midtread-roundtrip")
  val configSchema = "modularhwcomp.record.sperr-binary64-midtread-config"
  val coefficientSchema = "modularhwcomp.record.sperr-quantized-coefficient"

  val config: PayloadType.NumericRecord = PayloadType.NumericRecord(
    configSchema, Vector(NumericRecordField("q_bits", ScalarFormat.binary64)))
  val samples: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary64, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  val coefficient: PayloadType.NumericRecord = PayloadType.NumericRecord(
    coefficientSchema,
    Vector(
      NumericRecordField("magnitude", ScalarFormat.UInt(64)),
      NumericRecordField("nonnegative", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))))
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
      input: Option[NumericFieldReference]): NumericOperationPolicy =
    NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary64,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(destination),
      rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("error"))),
      inputDomains = Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("cfg", "q_bits"),
          NumericInputDomain.PositiveFiniteNonzero)) ++ input.map(reference =>
        ScopedNumericInputDomain(reference, NumericInputDomain.Finite)).toVector)

  val quantizer: ModuleContract = ModuleContract(
    identity = quantizerIdentity,
    displayName = "SPERR binary64 nearest-even mid-tread quantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, config, configuration,
        "one positive finite nonzero q locked for the complete frame"),
      PortContract("in", PortDirection.Input, samples, frameData,
        "one finite binary64 coefficient per framed beat"),
      PortContract("out", PortDirection.Output, coefficient, frameData,
        "upstream-compatible nearest-even sign/magnitude coefficient"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "typed pulse for invalid q, protocol, nonfinite input, or overflow")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(dequantizerIdentity),
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "sperr-v0.8.5-midtread",
      "coefficient-format" -> ScalarFormat.binary64.canonicalName),
    numericOperationPolicy = Some(policy(
      NumericFieldReference("out", "magnitude"),
      Some(NumericFieldReference("in", "samples")))))

  val dequantizer: ModuleContract = ModuleContract(
    identity = dequantizerIdentity,
    displayName = "SPERR binary64 inverse mid-tread quantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, config, configuration,
        "the exact positive finite q recovered from the SPERR conditioner"),
      PortContract("in", PortDirection.Input, coefficient, frameData,
        "one canonical sign/magnitude coefficient per framed beat"),
      PortContract("out", PortDirection.Output, samples, frameData,
        "one separately rounded binary64 inverse-quantized coefficient"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "typed pulse for invalid q, malformed sign/magnitude, or overflow")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(quantizerIdentity),
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = quantizer.elaborationParameters,
    numericOperationPolicy = Some(policy(
      NumericFieldReference("out", "samples"),
      None)))

  def roundTrip: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forward = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("quantizer", quantizer),
      quantizer)
    val inverse = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("dequantizer", dequantizer),
      dequantizer)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(forward, inverse),
      Vector(ModuleInstanceEdge(
        forward.identity, "out", inverse.identity, "in")))
  }
}
