/*
 * ReMoZ | manifest | FramedBinary32LinearQuantizationContracts
 *
 * Native contracts for fixed-size framed binary32 linear quantization.
 * - Methods: quantizer, dequantizer.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contracts for fixed-size framed binary32 linear quantization. */
object FramedBinary32LinearQuantizationContracts {
  val quantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.framed-binary32-linear-rna")
  val dequantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.framed-signed64-binary32-linear")

  private val cfgPayload = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-linear-frame-command",
    Vector(NumericRecordField("quantum_bits", ScalarFormat.binary32)))
  private val coefficientPayload = PayloadType.Scalar(
    ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat)
  private val indexPayload = PayloadType.Scalar(
    ScalarFormat.SInt(64), 1, ScalarEnvelope.FramedCodeBeat)
  private val cfg = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def ports(
      input: PayloadType,
      output: PayloadType,
      inputDescription: String,
      outputDescription: String): Vector[PortContract] = Vector(
    PortContract(
      "cfg", PortDirection.Input, cfgPayload, cfg,
      "one positive finite nonzero binary32 quantum retained for the frame"),
    PortContract("in", PortDirection.Input, input, frame, inputDescription),
    PortContract("out", PortDirection.Output, output, frame, outputDescription),
    PortContract(
      "error", PortDirection.Output,
      PayloadType.Record("modularhwcomp.record.stream-status"), status,
      "typed invalid-command, malformed-frame, or arithmetic rejection"))

  def quantizer(itemCount: Int): ModuleContract = ModuleContract(
    identity = quantizerIdentity,
    displayName = "Framed binary32 linear nearest-away quantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = ports(
      coefficientPayload,
      indexPayload,
      "exactly " + itemCount +
        " finite binary32 coefficients as one-active-lane SampleBeats",
      "exactly " + itemCount +
        " signed-int64 indices as one-active-lane CodeBeats; each is the " +
        "nearest/ties-away integer of the separately nearest-even binary32 " +
        "coefficient/quantum quotient"),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(dequantizerIdentity),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "item-count" -> itemCount.toString),
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesAway,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.Absolute,
      errorBoundSource = Some(ErrorBoundSource.ConfigurationField(
        "modularhwcomp.record.binary32-linear-frame-command", "quantum_bits")),
      rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("error"))),
      inputDomains = Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("cfg", "quantum_bits"),
          NumericInputDomain.PositiveFiniteNonzero),
        ScopedNumericInputDomain(
          NumericFieldReference("in", "samples"),
          NumericInputDomain.Finite)))))

  def dequantizer(itemCount: Int): ModuleContract = ModuleContract(
    identity = dequantizerIdentity,
    displayName = "Framed signed-int64 binary32 linear dequantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = ports(
      indexPayload,
      coefficientPayload,
      "exactly " + itemCount +
        " signed-int64 indices as one-active-lane CodeBeats",
      "exactly " + itemCount +
        " binary32 coefficients after separately nearest-even signed-int64 " +
        "conversion and multiplication by the retained quantum"),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(quantizerIdentity),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "item-count" -> itemCount.toString),
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.ResultSignCanonicalExactZeroPositive,
      overflow = OverflowPolicy.ToInfinity,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "samples")),
      rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("error"))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("cfg", "quantum_bits"),
        NumericInputDomain.PositiveFiniteNonzero)))))
}
