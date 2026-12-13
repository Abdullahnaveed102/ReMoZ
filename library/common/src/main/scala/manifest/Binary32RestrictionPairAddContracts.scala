/*
 * ReMoZ | manifest | Binary32RestrictionPairAddContracts
 * Strict native contract for reusable binary32 restriction arithmetic.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contract for reusable binary32 restriction arithmetic. */
object Binary32RestrictionPairAddContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.binary32-restriction-pair-add")
  val request: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-restriction-pair-request",
    Vector(
      NumericRecordField("middle_bits", ScalarFormat.binary32),
      NumericRecordField("left_accumulator_bits", ScalarFormat.binary32),
      NumericRecordField("right_accumulator_bits", ScalarFormat.binary32),
      NumericRecordField("left_weight_bits", ScalarFormat.binary32),
      NumericRecordField("right_weight_bits", ScalarFormat.binary32),
      NumericRecordField("reciprocal_width_bits", ScalarFormat.binary32)))
  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-restriction-pair-result",
    Vector(
      NumericRecordField("left_bits", ScalarFormat.binary32),
      NumericRecordField("right_bits", ScalarFormat.binary32),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))))
  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Ordered binary32 restriction pair accumulation",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, request, beat,
        "one finite middle value, two finite accumulators, two nonnegative " +
          "finite coordinate weights, and one positive finite reciprocal width"),
      PortContract(
        "out", PortDirection.Output, result, beat,
        "left and right accumulators after separately rounded weight multiply, " +
          "reciprocal multiply, and addition on each side; no FMA contraction, " +
          "with the bitwise OR of every IEEE exception field")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "architecture" -> "one-shared-multiplier-one-shared-adder",
      "operation-order" -> "left-weight-scale-add-then-right-weight-scale-add",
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
        NumericFieldReference("out", "left_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback(
          "out", "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains = Vector(
        "middle_bits", "left_accumulator_bits", "right_accumulator_bits"
      ).map(field => ScopedNumericInputDomain(
        NumericFieldReference("in", field), NumericInputDomain.Finite)) ++
        Vector("left_weight_bits", "right_weight_bits").map(field =>
          ScopedNumericInputDomain(
            NumericFieldReference("in", field),
            NumericInputDomain.NonnegativeFinite)) ++
        Vector(ScopedNumericInputDomain(
          NumericFieldReference("in", "reciprocal_width_bits"),
          NumericInputDomain.PositiveFiniteNonzero)))))
}
