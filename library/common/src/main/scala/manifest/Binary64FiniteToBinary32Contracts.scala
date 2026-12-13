/*
 * ReMoZ | manifest | Binary64FiniteToBinary32Contracts
 * Strict generic contract for finite binary64-to-binary32 narrowing.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict generic contract for finite binary64-to-binary32 narrowing. */
object Binary64FiniteToBinary32Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.finite-binary64-to-binary32-rne")

  val request: PayloadType.NumericRecord =
    FloatingIntegerConversionContracts.binary64Request
  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.finite-binary64-to-binary32-result",
    Vector(
      NumericRecordField("stored_bits", ScalarFormat.binary32),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))))

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Checked finite binary64 to binary32 nearest-even adapter",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract("in", PortDirection.Input, request, beat,
        "one raw binary64 stored pattern; finite normals, subnormals, and " +
          "both signed zeros are accepted"),
      PortContract("out", PortDirection.Output, result, beat,
        "one elastic nearest-even binary32 result; NaN, infinity, or finite " +
          "overflow returns canonical zero with is_valid false while the " +
          "IEEE exception flags remain explicit")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "destination-format" -> ScalarFormat.binary32.canonicalName,
      "source-format" -> ScalarFormat.binary64.canonicalName),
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
        NumericFieldReference("out", "stored_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback("out",
          "modularhwcomp.fallback.canonical-zero-invalid-result-with-flags")))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("in", "stored_bits"),
        NumericInputDomain.Finite)))))
}
