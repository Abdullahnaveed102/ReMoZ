/*
 * ReMoZ | manifest | Binary64ArithmeticContracts
 * Strict reusable contracts for correctly rounded IEEE binary64 services.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict reusable contracts for correctly rounded IEEE binary64 services. */
object Binary64ArithmeticContracts {
  val addSubtractIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary64-add-sub-rne-iterative")
  val divideIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary64-div-rne")
  val multiplyIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary64-mul-rne")

  val addSubtractRequest: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary64-add-sub-rne-request",
    Vector(
      NumericRecordField("lhs_bits", ScalarFormat.binary64),
      NumericRecordField("rhs_bits", ScalarFormat.binary64),
      NumericRecordField("subtract", ScalarFormat.UInt(1))))
  val divideRequest: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary64-div-rne-request",
    Vector(
      NumericRecordField("numerator_bits", ScalarFormat.binary64),
      NumericRecordField("denominator_bits", ScalarFormat.binary64)))
  val multiplyRequest: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary64-mul-rne-request",
    Vector(
      NumericRecordField("lhs_bits", ScalarFormat.binary64),
      NumericRecordField("rhs_bits", ScalarFormat.binary64)))
  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary64-rne-result",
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

  private def service(
      identity: ModuleIdentity,
      displayName: String,
      request: PayloadType.NumericRecord,
      inputDescription: String,
      outputDescription: String,
      architecture: String,
      revision: SchemaRevision = SchemaRevision(1, 0)
  ): ModuleContract = ModuleContract(
    identity = identity,
    displayName = displayName,
    schema = ContractSchema.moduleContract17,
    contractRevision = revision,
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract("in", PortDirection.Input, request, beat,
        inputDescription),
      PortContract("out", PortDirection.Output, result, beat,
        outputDescription)),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "architecture" -> architecture,
      "rounding" -> "nearest-ties-even"),
    numericOperationPolicy = Some(numericPolicy))

  val divide: ModuleContract = service(
    divideIdentity,
    "Compact iterative IEEE binary64 nearest-ties-even divide service",
    divideRequest,
    "one ordered bare ready/valid binary64 numerator/denominator request; " +
      "one operation is owned at a time",
    "one retained correctly rounded binary64 quotient and standard five IEEE " +
      "exception flags; latency is operand-class dependent and backpressure " +
      "blocks admission without changing the result",
    "registered-hardfloat-binary64-one-bit-recurrence-plus-registered-round-and-encode",
    revision = SchemaRevision(1, 3))

  val addSubtract: ModuleContract = service(
    addSubtractIdentity,
    "Iterative IEEE binary64 nearest-ties-even add/subtract service",
    addSubtractRequest,
    "one ordered bare ready/valid pair of raw IEEE binary64 operands plus an " +
      "add/subtract selector; one request is owned at a time",
    "one retained correctly rounded binary64 sum or difference and standard " +
      "five IEEE exception flags; classified, aligned, normalized, and rounded " +
      "states preserve the response under backpressure",
    "registered-iterative-classify-align-add-normalize-round")

  val multiply: ModuleContract = service(
    multiplyIdentity,
    "Registered partial-product IEEE binary64 nearest-ties-even multiply service",
    multiplyRequest,
    "one ordered bare ready/valid pair of raw IEEE binary64 operands; one " +
      "request is owned at a time",
    "one retained correctly rounded binary64 product and standard five IEEE " +
      "exception flags; four narrow partial products, two accumulation stages, " +
      "rounding, and registered stored-word encoding preserve backpressure",
    "registered-four-partial-product-plus-round-plus-encode")
}
