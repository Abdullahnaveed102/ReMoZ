/*
 * ReMoZ | manifest | MgardFp32LinfQuantum64Contracts
 * Native contract for the selected MGARD L-infinity quantum rule.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for the selected MGARD L-infinity quantum rule. */
object MgardFp32LinfQuantum64Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-1d-64-linf-quantum")

  val request: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.mgard-fp32-linf-tolerance",
    Vector(NumericRecordField("tolerance_bits", ScalarFormat.binary32)))
  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.mgard-fp32-linf-quantum",
    Vector(
      NumericRecordField("quantum_bits", ScalarFormat.binary32),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))))

  private val numericBeat = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Beat,
    OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "MGARD FP32 1-D 64-sample L-infinity quantum derivation",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, request, numericBeat,
        "one runtime positive finite nonzero binary32 absolute L-infinity " +
          "tolerance for the selected frame profile"),
      PortContract(
        "out", PortDirection.Output, result, numericBeat,
        "quantum_bits follows MGARD 1.6.0 operation order: first " +
          "RNE32(2.0F*tolerance_bits), then division by the exact denominator " +
          "7*(1+3^1)=28 and RNE32 storage; overflow and zero-rounded results " +
          "are canonical invalid")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-linf-linear-quantum",
      "dimension" -> "1",
      "hierarchy-levels" -> "7",
      "sample-count" -> "64",
      "source-format" -> ScalarFormat.binary32.canonicalName),
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "quantum_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback(
          "out", "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("in", "tolerance_bits"),
        NumericInputDomain.PositiveFiniteNonzero)))))
}
