/*
 * ReMoZ | manifest | Binary64SymmetricLiftingUpdateContracts
 * Strict native contract for an ordered binary64 symmetric lifting update.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contract for an ordered binary64 symmetric lifting update. */
object Binary64SymmetricLiftingUpdateContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary64-symmetric-lifting-update")

  val request: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary64-symmetric-lifting-update-request",
    Vector(
      NumericRecordField("center_bits", ScalarFormat.binary64),
      NumericRecordField("left_bits", ScalarFormat.binary64),
      NumericRecordField("right_bits", ScalarFormat.binary64),
      NumericRecordField("coefficient_bits", ScalarFormat.binary64),
      NumericRecordField("subtract_product", ScalarFormat.UInt(1))))
  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary64-symmetric-lifting-update-result",
    Vector(
      NumericRecordField("stored_bits", ScalarFormat.binary64),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))))

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private val numericPolicy = NumericOperationPolicy(
    rounding = RoundingMode.NearestTiesEven,
    nan = NaNPolicy.CanonicalizeQuiet,
    infinity = InfinityPolicy.IeeePropagate,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.ToInfinity,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.binary64,
    errorGuarantee = ErrorGuarantee.CorrectlyRounded,
    correctlyRoundedDestination = Some(
      NumericFieldReference("out", "stored_bits")))

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Ordered IEEE binary64 symmetric lifting update",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, request, beat,
        "one center, two symmetric neighbors, one coefficient, and an add or " +
          "subtract selector; all numeric values are raw IEEE binary64 words"),
      PortContract(
        "out", PortDirection.Output, result, beat,
        "the exact stored-bit result of separately rounded neighbor addition, " +
          "coefficient multiplication, and center update, plus the bitwise OR " +
          "of all three five-bit IEEE exception fields")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "operation-order" -> "sum-neighbors-then-multiply-then-update-center",
      "architecture" -> "one-iterative-adder-one-registered-multiplier"),
    numericOperationPolicy = Some(numericPolicy))
}
