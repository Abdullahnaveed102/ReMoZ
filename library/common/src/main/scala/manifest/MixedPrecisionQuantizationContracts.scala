/*
 * ReMoZ | manifest | MixedPrecisionQuantizationContracts
 *
 * Native contract for mixed FP32/FP64 signed-coefficient reconstruction.
 * - Definitions: Binary32SignedCoefficientScaleAddContracts,
 *   Binary32Binary64AbsoluteErrorCheckerContracts.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for mixed FP32/FP64 signed-coefficient reconstruction. */
object Binary32SignedCoefficientScaleAddContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary32-signed-coefficient-scale-add")

  val request: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-signed-coefficient-scale-add-request",
    Vector(
      NumericRecordField("prediction_bits", ScalarFormat.binary32),
      NumericRecordField("coefficient", ScalarFormat.SInt(32)),
      NumericRecordField("scale_bits", ScalarFormat.binary64)))
  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-signed-coefficient-scale-add-result",
    Vector(
      NumericRecordField("reconstructed_bits", ScalarFormat.binary32),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1))))

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Mixed-precision signed-coefficient reconstruction",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, request, beat,
        "one finite binary32 prediction, any signed-int32 coefficient, and " +
          "one positive finite nonzero binary64 scale"),
      PortContract(
        "out", PortDirection.Output, result, beat,
        "the exact stored result of binary64(coefficient)*scale, followed by " +
          "binary64(prediction)+product, followed by one nearest-even binary32 " +
          "narrowing; binary64 operations are independently rounded and not fused")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "operation-order" ->
        "coefficient-widen-multiply-prediction-widen-add-binary32-narrow"),
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.PreserveDistinct,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary64,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "reconstructed_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback(
          "out", "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains = Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("in", "prediction_bits"),
          NumericInputDomain.Finite),
        ScopedNumericInputDomain(
          NumericFieldReference("in", "scale_bits"),
          NumericInputDomain.PositiveFiniteNonzero)))))
}

/** Native contract for the FP32-difference/FP64-bound predicate. */
object Binary32Binary64AbsoluteErrorCheckerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.proof.binary32-difference-binary64-bound")

  val request: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-binary64-absolute-error-check-request",
    Vector(
      NumericRecordField("original_bits", ScalarFormat.binary32),
      NumericRecordField("reconstructed_bits", ScalarFormat.binary32),
      NumericRecordField("error_bound_bits", ScalarFormat.binary64)))
  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-binary64-absolute-error-check-result",
    Vector(
      NumericRecordField("within_bound", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("status", ScalarFormat.UInt(4))))

  private val requestSemantics = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private val resultSemantics = PortSemantics(
    PortRole.Status, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "FP32 difference against FP64 absolute-error bound",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.ProtocolController,
    interfaceProfile = InterfaceProfile.ProtocolControl,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, request, requestSemantics,
        "one finite binary32 original/reconstructed pair and one positive " +
          "finite nonzero binary64 error bound"),
      PortContract(
        "out", PortDirection.Output, result, resultSemantics,
        "one durable result for the exact specified predicate: subtract in " +
          "binary32, clear the sign of the rounded difference, widen exactly " +
          "to binary64, then compare numerically less than or equal to the bound")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "predicate-order" ->
        "binary32-subtract-absolute-exact-widen-binary64-less-equal"))
}
