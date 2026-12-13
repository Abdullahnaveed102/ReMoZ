/*
 * ReMoZ | manifest | Binary32AddSubRneContracts
 *
 * Native schema-1.7 contract for the generic binary32 RNE add/subtract service.
 * - Method: service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.7 contract for the generic binary32 RNE add/subtract service.
  *
  * Correct rounding applies only to the arithmetic result field. Exception
  * flags remain explicit metadata; this primitive does not establish a codec
  * error bound or select a raw fallback.
  */
object Binary32AddSubRneContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary32-add-sub-rne"
  )

  val requestSchema: String =
    "modularhwcomp.record.binary32-add-sub-rne-request"
  val resultSchema: String =
    "modularhwcomp.record.binary32-add-sub-rne-result"

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(
      NumericRecordField("lhs_bits", ScalarFormat.binary32),
      NumericRecordField("rhs_bits", ScalarFormat.binary32),
      NumericRecordField("subtract", ScalarFormat.UInt(1))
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
    displayName = "IEEE binary32 nearest-ties-even add/subtract service",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 1),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = requestPayload,
        semantics = beatData,
        description =
          "one bare ready/valid request carrying two raw IEEE binary32 operands " +
            "and an operation bit; subtract zero selects lhs plus rhs and " +
            "subtract one selects lhs minus rhs"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one registered result per accepted request; stored_bits is the " +
            "correctly rounded IEEE binary32 result using nearest-ties-even, " +
            "gradual underflow, tininess after rounding, infinity propagation, " +
            "and canonical quiet NaN output; exception_flags are invalid, " +
            "infinite, overflow, underflow, and inexact from bit four to zero; " +
            "the two-stage elastic pipeline accepts one request per advancing " +
            "cycle and holds the complete record stable under backpressure"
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

/**
  * Contract instance for the portable multi-cycle implementation.
  *
  * The stable semantic module identity and numeric policy are shared with the
  * elastic HardFloat implementation. The architecture binding keeps their
  * distinct reservation/cadence choices visible to instance selection.
  */
object Binary32AddSubRneIterativeContracts {
  val service: ModuleContract = Binary32AddSubRneContracts.service.copy(
    displayName =
      "IEEE binary32 nearest-ties-even iterative add/subtract service",
    contractRevision = SchemaRevision(1, 2),
    ports = Binary32AddSubRneContracts.service.ports.map {
      case port if port.name == "out" =>
        port.copy(description =
          "one registered result per accepted request; stored_bits and " +
            "exception_flags exactly match the generic binary32 add/subtract " +
            "policy; one request is owned at a time, finite arithmetic has a " +
            "worst-case initiation interval of eight cycles, a stalled result " +
            "freezes admission, and no same-edge turnover is supported")
      case port => port
    },
    elaborationParameters = ElaborationParameterBinding.canonical(
      "architecture" -> "portable-multicycle-iterative",
      "worst-case-initiation-interval-cycles" -> "8"
    )
  )
}
