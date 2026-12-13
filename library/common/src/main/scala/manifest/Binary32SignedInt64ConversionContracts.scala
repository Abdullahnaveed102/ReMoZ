/*
 * ReMoZ | manifest | Binary32SignedInt64ConversionContracts
 * Strict reusable contracts for binary32/signed-int64 numeric conversion.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict reusable contracts for binary32/signed-int64 numeric conversion. */
object Binary32SignedInt64ConversionContracts {
  val toSignedIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.binary32-to-signed64-rna")
  val fromSignedIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.signed64-to-binary32-rne")

  private val beat = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Beat,
    OrderingSemantics.InOrder)
  private def record(
      schema: String,
      fields: (String, ScalarFormat)*): PayloadType.NumericRecord =
    PayloadType.NumericRecord(schema, fields.map { case (name, format) =>
      NumericRecordField(name, format)
    }.toVector)

  val binary32Request: PayloadType.NumericRecord = record(
    "modularhwcomp.record.binary32-rna-to-signed64-request",
    "stored_bits" -> ScalarFormat.binary32)
  val signed64Result: PayloadType.NumericRecord = record(
    "modularhwcomp.record.binary32-rna-to-signed64-result",
    "value_bits" -> ScalarFormat.SInt(64),
    "is_valid" -> ScalarFormat.UInt(1),
    "inexact" -> ScalarFormat.UInt(1))
  val signed64Request: PayloadType.NumericRecord = record(
    "modularhwcomp.record.signed64-rne-to-binary32-request",
    "value_bits" -> ScalarFormat.SInt(64))
  val binary32Result: PayloadType.NumericRecord = record(
    "modularhwcomp.record.signed64-rne-to-binary32-result",
    "stored_bits" -> ScalarFormat.binary32,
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
    numericOperationPolicy = Some(policy))

  val toSigned: ModuleContract = service(
    toSignedIdentity,
    "Checked binary32 to signed-int64 nearest-away adapter",
    binary32Request,
    signed64Result,
    NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesAway,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "value_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback(
          "out", "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("in", "stored_bits"),
        NumericInputDomain.Finite))),
    "one IEEE-binary32 stored word; finite values whose nearest/ties-away " +
      "integer fits signed-int64 are accepted",
    "one two's-complement signed-int64 result with validity and inexact flags")

  val fromSigned: ModuleContract = service(
    fromSignedIdentity,
    "Signed-int64 to binary32 nearest-even adapter",
    signed64Request,
    binary32Result,
    NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.NotApplicable,
      infinity = InfinityPolicy.NotApplicable,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.ResultSignCanonicalExactZeroPositive,
      overflow = OverflowPolicy.NotApplicable,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.SInt(64),
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "stored_bits"))),
    "one complete two's-complement signed-int64 value",
    "one correctly rounded finite binary32 result and IEEE exception flags")
}
