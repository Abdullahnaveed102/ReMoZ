/*
 * ReMoZ | manifest | Binary64NearestEvenIntegerConversionContracts
 * Strict reusable contracts for nearest-even binary64/int64 conversion.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict reusable contracts for nearest-even binary64/int64 conversion. */
object Binary64NearestEvenIntegerConversionContracts {
  val toSignedIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.binary64-to-signed64-rne")
  val fromUnsignedIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.unsigned64-to-binary64-rne")

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private def record(
      schema: String,
      fields: (String, ScalarFormat)*
  ): PayloadType.NumericRecord = PayloadType.NumericRecord(
    schema, fields.map { case (name, format) =>
      NumericRecordField(name, format)
    }.toVector)

  val binary64Request: PayloadType.NumericRecord = record(
    "modularhwcomp.record.binary64-rne-to-signed64-request",
    "stored_bits" -> ScalarFormat.binary64)
  val signed64Result: PayloadType.NumericRecord = record(
    "modularhwcomp.record.binary64-rne-to-signed64-result",
    "value_bits" -> ScalarFormat.SInt(64),
    "is_valid" -> ScalarFormat.UInt(1),
    "inexact" -> ScalarFormat.UInt(1))
  val unsigned64Request: PayloadType.NumericRecord = record(
    "modularhwcomp.record.unsigned64-rne-to-binary64-request",
    "value" -> ScalarFormat.UInt(64))
  val binary64Result: PayloadType.NumericRecord = record(
    "modularhwcomp.record.unsigned64-rne-to-binary64-result",
    "stored_bits" -> ScalarFormat.binary64,
    "exception_flags" -> ScalarFormat.UInt(5))

  private def service(
      identity: ModuleIdentity,
      displayName: String,
      input: PayloadType.NumericRecord,
      output: PayloadType.NumericRecord,
      policy: NumericOperationPolicy,
      inputDescription: String,
      outputDescription: String): ModuleContract = ModuleContract(
    identity = identity,
    displayName = displayName,
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract("in", PortDirection.Input, input, beat, inputDescription),
      PortContract("out", PortDirection.Output, output, beat, outputDescription)),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty,
    numericOperationPolicy = Some(policy))

  val toSigned: ModuleContract = service(
    toSignedIdentity,
    "Checked binary64 to signed-int64 nearest-even adapter",
    binary64Request,
    signed64Result,
    NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary64,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "value_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback("out",
          "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("in", "stored_bits"),
        NumericInputDomain.Finite))),
    "one binary64 stored word; finite values whose nearest-even integer fits " +
      "signed-int64 are accepted",
    "one two's-complement signed-int64 result with validity and inexact flags")

  val fromUnsigned: ModuleContract = service(
    fromUnsignedIdentity,
    "Unsigned-int64 to binary64 nearest-even adapter",
    unsigned64Request,
    binary64Result,
    NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.NotApplicable,
      infinity = InfinityPolicy.NotApplicable,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.ResultSignCanonicalExactZeroPositive,
      overflow = OverflowPolicy.NotApplicable,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.UInt(64),
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "stored_bits"))),
    "one complete unsigned-int64 value",
    "one correctly rounded finite binary64 value and IEEE exception flags")
}
