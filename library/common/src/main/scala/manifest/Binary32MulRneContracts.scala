/*
 * ReMoZ | manifest | Binary32MulRneContracts
 *
 * Native schema-1.7 contract for generic correctly rounded binary32 multiply.
 * - Method: service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for generic correctly rounded binary32 multiply. */
object Binary32MulRneContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary32-mul-rne"
  )

  val requestSchema: String =
    "modularhwcomp.record.binary32-mul-rne-request"
  val resultSchema: String =
    "modularhwcomp.record.binary32-mul-rne-result"

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(
      NumericRecordField("lhs_bits", ScalarFormat.binary32),
      NumericRecordField("rhs_bits", ScalarFormat.binary32)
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
    displayName = "IEEE binary32 nearest-ties-even multiply service",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 3),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = requestPayload,
        semantics = beatData,
        description =
          "one bare ready/valid request carrying two raw IEEE binary32 operands"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one registered correctly rounded binary32 product per accepted " +
            "request using nearest-ties-even, gradual underflow, tininess after " +
            "rounding, infinity propagation, and canonical quiet NaN output; " +
            "exception_flags are invalid, infinite, overflow, underflow, and " +
            "inexact from bit four to zero; the four-stage elastic operand, " +
            "decode, raw-product, and rounding pipeline preserves order and every " +
            "stalled result atomically while backpressuring admission"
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

/** Architecture-bound contract for the portable iterative multiplier. */
object Binary32MulRneIterativeContracts {
  val service: ModuleContract = Binary32MulRneContracts.service.copy(
    displayName =
      "IEEE binary32 nearest-ties-even iterative multiply service",
    contractRevision = SchemaRevision(1, 4),
    ports = Binary32MulRneContracts.service.ports.map {
      case port if port.name == "out" =>
        port.copy(description =
          "one registered result per accepted request; stored_bits and " +
            "exception_flags exactly match the generic binary32 multiply " +
            "policy; one request is owned at a time, finite arithmetic has a " +
            "worst-case initiation interval of 31 cycles, a stalled result " +
            "freezes admission, and no same-edge turnover is supported")
      case port => port
    },
    elaborationParameters = ElaborationParameterBinding.canonical(
      "architecture" -> "portable-multicycle-iterative",
      "significand-product-iterations" -> "24",
      "worst-case-initiation-interval-cycles" -> "31"
    )
  )
}
