/*
 * ReMoZ | manifest | Binary32WeightedInterpolationAddContracts
 * Native contract for coordinate-aware binary32 interpolation arithmetic.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for coordinate-aware binary32 interpolation arithmetic. */
object Binary32WeightedInterpolationAddContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.binary32-weighted-interpolation-add")

  val request: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-weighted-interpolation-add-request",
    Vector(
      NumericRecordField("target_bits", ScalarFormat.binary32),
      NumericRecordField("left_bits", ScalarFormat.binary32),
      NumericRecordField("right_bits", ScalarFormat.binary32),
      NumericRecordField("left_weight_bits", ScalarFormat.binary32),
      NumericRecordField("right_weight_bits", ScalarFormat.binary32),
      NumericRecordField("reciprocal_width_bits", ScalarFormat.binary32)))
  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-weighted-interpolation-add-result",
    Vector(
      NumericRecordField("stored_bits", ScalarFormat.binary32),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))))

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Ordered binary32 weighted interpolation accumulation",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, request, beat,
        "one finite target and two finite endpoint values, two nonnegative " +
          "finite distances, and one positive finite reciprocal width"),
      PortContract(
        "out", PortDirection.Output, result, beat,
        "the exact stored-bit result of separately rounded left*left_weight, " +
          "right*right_weight, term addition, reciprocal multiplication, and " +
          "target addition; the products are not contracted into an FMA and " +
          "all IEEE exception fields are combined")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "operation-order" ->
        "left-product-right-product-sum-scale-target-add",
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
        "target_bits", "left_bits", "right_bits"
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
