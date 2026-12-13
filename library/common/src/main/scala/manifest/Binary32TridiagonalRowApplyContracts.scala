/*
 * ReMoZ | manifest | Binary32TridiagonalRowApplyContracts
 * Strict native contract for reusable binary32 tridiagonal row arithmetic.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contract for reusable binary32 tridiagonal row arithmetic. */
object Binary32TridiagonalRowApplyContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.binary32-tridiagonal-row-apply")
  val request: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-tridiagonal-row-apply-request",
    Vector(
      NumericRecordField("lower_value_bits", ScalarFormat.binary32),
      NumericRecordField("center_value_bits", ScalarFormat.binary32),
      NumericRecordField("upper_value_bits", ScalarFormat.binary32),
      NumericRecordField("lower_coefficient_bits", ScalarFormat.binary32),
      NumericRecordField("diagonal_coefficient_bits", ScalarFormat.binary32),
      NumericRecordField("upper_coefficient_bits", ScalarFormat.binary32),
      NumericRecordField("has_lower", ScalarFormat.UInt(1)),
      NumericRecordField("has_upper", ScalarFormat.UInt(1))))
  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-tridiagonal-row-apply-result",
    Vector(
      NumericRecordField("stored_bits", ScalarFormat.binary32),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))))
  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Ordered binary32 tridiagonal matrix-row application",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, request, beat,
        "one finite lower/center/upper value and coefficient tuple with " +
          "explicit endpoint-neighbor presence flags"),
      PortContract(
        "out", PortDirection.Output, result, beat,
        "the independently rounded lower-times-a plus center-times-b plus " +
          "upper-times-c result in canonical row order, skipping absent terms")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "architecture" -> "one-shared-multiplier-one-shared-adder",
      "operation-order" -> "lower-center-add-then-upper-add",
      "source-format" -> ScalarFormat.binary32.canonicalName),
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.PreserveDistinct,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "stored_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback(
          "out", "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains = Vector(
        "lower_value_bits", "center_value_bits", "upper_value_bits",
        "lower_coefficient_bits", "diagonal_coefficient_bits",
        "upper_coefficient_bits").map(field => ScopedNumericInputDomain(
          NumericFieldReference("in", field), NumericInputDomain.Finite)))))
}
