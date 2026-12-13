/*
 * ReMoZ | manifest | MgardFp32CoefficientCodecContracts
 * Reciprocal family contracts for the selected MGARD coefficient coding.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Reciprocal family contracts for the selected MGARD coefficient coding. */
object MgardFp32CoefficientCodecContracts {
  val quantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-1d-64-linf-coefficient-quantizer")
  val dequantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-1d-64-linf-coefficient-dequantizer")

  private val coefficients = PayloadType.Scalar(
    ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat)
  private val indices = PayloadType.Scalar(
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
      "cfg", PortDirection.Input,
      MgardFp32LinfQuantum64Contracts.request, cfg,
      "one positive finite nonzero absolute L-infinity tolerance"),
    PortContract("in", PortDirection.Input, input, frame, inputDescription),
    PortContract("out", PortDirection.Output, output, frame, outputDescription),
    PortContract(
      "error", PortDirection.Output,
      PayloadType.Record("modularhwcomp.record.stream-status"), status,
      "typed tolerance, framing, or arithmetic rejection"))

  private val toleranceBound = ErrorBoundSource.ConfigurationField(
    "modularhwcomp.record.mgard-fp32-linf-tolerance", "tolerance_bits")

  val quantizer: ModuleContract = ModuleContract(
    identity = quantizerIdentity,
    displayName = "MGARD FP32 1-D 64 L-infinity coefficient quantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = ports(
      coefficients,
      indices,
      "exactly 64 finite multilevel coefficients in shuffled hierarchy order",
      "exactly 64 MGARD 1.6.0 signed-int64 linear-quantization indices"),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.AbsoluteErrorBound(
      "paired reconstruction absolute error <= tolerance_bits"),
    maxOutputPerInput = Some(1),
    inverse = Some(dequantizerIdentity),
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-fp32-linf-linear-quantization",
      "dimension" -> "1",
      "sample-count" -> "64"),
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
      errorBoundSource = Some(toleranceBound),
      rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("error"))),
      inputDomains = Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("cfg", "tolerance_bits"),
          NumericInputDomain.PositiveFiniteNonzero),
        ScopedNumericInputDomain(
          NumericFieldReference("in", "samples"),
          NumericInputDomain.Finite)))))

  val dequantizer: ModuleContract = ModuleContract(
    identity = dequantizerIdentity,
    displayName = "MGARD FP32 1-D 64 L-infinity coefficient dequantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = ports(
      indices,
      coefficients,
      "exactly 64 signed-int64 indices from the selected MGARD profile",
      "exactly 64 separately nearest-even binary32 dequantized coefficients"),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(quantizerIdentity),
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-fp32-linf-linear-dequantization",
      "dimension" -> "1",
      "sample-count" -> "64"),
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
        NumericFieldReference("cfg", "tolerance_bits"),
        NumericInputDomain.PositiveFiniteNonzero)))))
}
