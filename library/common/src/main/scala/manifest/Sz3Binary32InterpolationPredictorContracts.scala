/*
 * ReMoZ | manifest | Sz3Binary32InterpolationPredictorContracts
 * Native contract for the family-specific SZ3 binary32 interpolation service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for the family-specific SZ3 binary32 interpolation service. */
object Sz3Binary32InterpolationPredictorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sz3.binary32-interpolation-predictor"
  )
  val requestSchema =
    "modularhwcomp.record.sz3-binary32-prediction-request"
  val resultSchema =
    "modularhwcomp.record.sz3-binary32-prediction-result"

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(
      NumericRecordField("original_bits", ScalarFormat.binary32),
      NumericRecordField("first_bits", ScalarFormat.binary32),
      NumericRecordField("second_bits", ScalarFormat.binary32),
      NumericRecordField("kind", ScalarFormat.UInt(2)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))
    )
  )
  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("original_bits", ScalarFormat.binary32),
      NumericRecordField("predicted_bits", ScalarFormat.binary32),
      NumericRecordField("arithmetic_exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("status", ScalarFormat.UInt(4)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))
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
    nan = NaNPolicy.IeeePropagate,
    infinity = InfinityPolicy.IeeePropagate,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.ToInfinity,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.binary32,
    errorGuarantee = ErrorGuarantee.CorrectlyRounded,
    correctlyRoundedDestination = Some(
      NumericFieldReference("out", "predicted_bits")
    )
  )

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "SZ3 binary32 one-dimensional interpolation predictor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = requestPayload,
        semantics = beatData,
        description =
          "one zero, copy-left, linear, or linear-extrapolation request; zero " +
            "requires frame_start and canonical +0 operands, copy-left requires " +
            "a canonical +0 unused second operand, and arithmetic formulas round " +
            "to binary32 after every operation without contraction"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one retained ordered result; malformed integration records return " +
            "is_valid=false, ProtocolViolation, and canonical-zero fields; valid " +
            "records preserve original bits and markers, produce the exact " +
            "selected-profile prediction, and OR all five child arithmetic flags; " +
            "NaN or infinity arithmetic remains a valid arithmetic result for the " +
            "downstream quantizer to route as unpredictable"
      )
    ),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("sz3"),
    elaborationParameters = Vector.empty,
    numericOperationPolicy = Some(numericPolicy)
  )
}
