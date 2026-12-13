/*
 * ReMoZ | manifest | FloatingIntegerConversionContracts
 * Strict reusable contracts for the explicit SZp floating/integer boundaries.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict reusable contracts for the explicit SZp floating/integer boundaries. */
object FloatingIntegerConversionContracts {
  val widenIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.finite-binary32-to-binary64")
  val truncateIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.binary64-to-signed32-toward-zero")
  val signedToFloatIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.signed32-to-binary32-rne")

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private def numericRecord(
      schema: String,
      fields: (String, ScalarFormat)*
  ): PayloadType.NumericRecord = PayloadType.NumericRecord(
    schema, fields.map { case (name, format) =>
      NumericRecordField(name, format)
    }.toVector)

  val binary32Request = numericRecord(
    "modularhwcomp.record.binary32-stored-request",
    "stored_bits" -> ScalarFormat.binary32)
  val widenResult = numericRecord(
    "modularhwcomp.record.finite-binary32-to-binary64-result",
    "stored_bits" -> ScalarFormat.binary64,
    "is_valid" -> ScalarFormat.UInt(1),
    "exception_flags" -> ScalarFormat.UInt(5))
  val binary64Request = numericRecord(
    "modularhwcomp.record.binary64-stored-request",
    "stored_bits" -> ScalarFormat.binary64)
  val truncateResult = numericRecord(
    "modularhwcomp.record.binary64-to-signed32-result",
    "value_bits" -> ScalarFormat.SInt(32),
    "is_valid" -> ScalarFormat.UInt(1),
    "inexact" -> ScalarFormat.UInt(1))
  val signed32Request = numericRecord(
    "modularhwcomp.record.signed32-value-request",
    "value_bits" -> ScalarFormat.SInt(32))
  val binary32Result = numericRecord(
    "modularhwcomp.record.signed32-to-binary32-result",
    "stored_bits" -> ScalarFormat.binary32,
    "exception_flags" -> ScalarFormat.UInt(5))

  private def contract(
      identity: ModuleIdentity,
      displayName: String,
      input: PayloadType.NumericRecord,
      output: PayloadType.NumericRecord,
      inputDescription: String,
      outputDescription: String,
      policy: NumericOperationPolicy
  ): ModuleContract = ModuleContract(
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

  val widen: ModuleContract = contract(
    widenIdentity,
    "Checked exact finite binary32 to binary64 widening adapter",
    binary32Request,
    widenResult,
    "one raw binary32 stored pattern; finite normals, subnormals, and both " +
      "signed zeros are accepted, while NaN and infinity are rejected",
    "one elastic exact binary64 representation with is_valid=true; rejected " +
      "patterns return canonical zero with is_valid=false",
    NumericOperationPolicy(
      rounding = RoundingMode.Exact,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.PreserveDistinct,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.ExactValue,
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback("out",
          "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("in", "stored_bits"),
        NumericInputDomain.Finite))))

  val truncate: ModuleContract = contract(
    truncateIdentity,
    "Checked binary64 to signed-int32 toward-zero adapter",
    binary64Request,
    truncateResult,
    "one raw binary64 word; only finite values whose toward-zero result fits " +
      "signed int32 are accepted",
    "one elastic two's-complement signed-int32 result plus is_valid and inexact; " +
      "NaN, infinity, or range overflow returns canonical zero invalid",
    NumericOperationPolicy(
      rounding = RoundingMode.TowardZero,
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
        NumericInputDomain.Finite))))

  val signedToBinary32: ModuleContract = contract(
    signedToFloatIdentity,
    "Signed-int32 to binary32 nearest-ties-even adapter",
    signed32Request,
    binary32Result,
    "one complete signed-int32 value in two's-complement representation",
    "one elastic finite binary32 result correctly rounded nearest-ties-even " +
      "with the standard five IEEE exception flags",
    NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.NotApplicable,
      infinity = InfinityPolicy.NotApplicable,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.ResultSignCanonicalExactZeroPositive,
      overflow = OverflowPolicy.NotApplicable,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.SInt(32),
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "stored_bits"))))
}
