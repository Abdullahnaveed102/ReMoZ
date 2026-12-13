/*
 * ReMoZ | manifest | HpezBinary32InterpolationPredictorContracts
 * Native contract for HPEZ/QoZ 2.0 binary32 interpolation selection.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for HPEZ/QoZ 2.0 binary32 interpolation selection. */
object HpezBinary32InterpolationPredictorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.hpez.binary32-interpolation-predictor")

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.hpez-binary32-prediction-request",
    Vector(
      NumericRecordField("original_bits", ScalarFormat.binary32),
      NumericRecordField("kind", ScalarFormat.UInt(4))) ++
      (0 until 6).map(index =>
        NumericRecordField(s"operand_${index}_bits", ScalarFormat.binary32)) ++
      Vector(
        NumericRecordField("frame_start", ScalarFormat.UInt(1)),
        NumericRecordField("frame_end", ScalarFormat.UInt(1))))

  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.hpez-binary32-prediction-result",
    Vector(
      NumericRecordField("original_bits", ScalarFormat.binary32),
      NumericRecordField("predicted_bits", ScalarFormat.binary32),
      NumericRecordField(
        "arithmetic_exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("status", ScalarFormat.UInt(4)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))))

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "HPEZ binary32 interpolation predictor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, requestPayload, beat,
        "one finite original value and the exact two, three, four, five, or six " +
          "finite coordinate-ordered operands required by the selected linear, " +
          "Lorenzo, boundary-quadratic, extrapolation, natural/not-a-knot " +
          "cubic, or adjacent cubic kind; every unused lane is canonical +0"),
      PortContract(
        "out", PortDirection.Output, resultPayload, beat,
        "one retained result preserving the original value and frame markers; " +
          "the selected HPEZ formula is evaluated with separately nearest-even " +
          "products, left-to-right additions, and true division by the generic " +
          "rational service without contraction")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "arithmetic-service" ->
        Binary32RationalLinearCombinationContracts.identity.value,
      "hpez-profile" -> "qoz-2.0-interpolation-formulas"),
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
        NumericFieldReference("out", "predicted_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback(
          "out", "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains =
        Vector(ScopedNumericInputDomain(
          NumericFieldReference("in", "original_bits"),
          NumericInputDomain.Finite)) ++
        (0 until 6).map(index => ScopedNumericInputDomain(
          NumericFieldReference("in", s"operand_${index}_bits"),
          NumericInputDomain.Finite)))))
}
