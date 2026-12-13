/*
 * ReMoZ | manifest | Binary32DivRneContracts
 *
 * Native schema-1.7 contract for generic correctly rounded binary32 division.
 * - Method: service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for generic correctly rounded binary32 division. */
object Binary32DivRneContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary32-div-rne"
  )

  val requestSchema: String =
    "modularhwcomp.record.binary32-div-rne-request"
  val resultSchema: String =
    "modularhwcomp.record.binary32-div-rne-result"

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(
      NumericRecordField("numerator_bits", ScalarFormat.binary32),
      NumericRecordField("denominator_bits", ScalarFormat.binary32)
    )
  )
  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("stored_bits", ScalarFormat.binary32),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))
    )
  )

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  val numericPolicy: NumericOperationPolicy = NumericOperationPolicy(
    rounding = RoundingMode.NearestTiesEven,
    nan = NaNPolicy.CanonicalizeQuiet,
    infinity = InfinityPolicy.IeeePropagate,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.ToInfinity,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.binary32,
    errorGuarantee = ErrorGuarantee.CorrectlyRounded,
    correctlyRoundedDestination = Some(
      NumericFieldReference("out", "stored_bits")
    )
  )

  def service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Iterative IEEE binary32 nearest-ties-even divide service",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = requestPayload,
        semantics = beatData,
        description =
          "one bare ready/valid numerator and denominator pair; at most one " +
            "division is active and a retained output blocks another request"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one registered correctly rounded binary32 quotient per accepted " +
            "request using nearest-ties-even, gradual underflow, tininess after " +
            "rounding, IEEE infinity behavior, and canonical quiet NaN output; " +
            "exception_flags are invalid, infinite, overflow, underflow, and " +
            "inexact from bit four to zero; iterative latency is operand-class " +
            "dependent and the complete result remains stable under backpressure"
      )
    ),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty,
    numericOperationPolicy = Some(numericPolicy)
  )
}
