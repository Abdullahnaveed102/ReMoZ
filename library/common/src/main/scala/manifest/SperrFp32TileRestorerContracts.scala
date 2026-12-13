/*
 * ReMoZ | manifest | SperrFp32TileRestorerContracts
 * Strict native contract for SPERR's reciprocal FP32 tile restoration step.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contract for SPERR's reciprocal FP32 tile restoration step. */
object SperrFp32TileRestorerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary32-tile16x16-restorer")

  val summary: PayloadType.NumericRecord =
    SperrFp32TileConditionerContracts.summary
  val conditioned: PayloadType.Scalar =
    SperrFp32TileConditionerContracts.conditioned
  val restored: PayloadType.Scalar =
    SperrFp32TileConditionerContracts.source
  val status: PayloadType.Record =
    SperrFp32TileConditionerContracts.status

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "SPERR binary32 16x16 tile restorer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("summary", PortDirection.Input, summary, frameMetadata,
        "one validated conditioner record; a constant record expands without " +
          "conditioned input, while a nonconstant record precedes 256 values"),
      PortContract("in", PortDirection.Input, conditioned, frameData,
        "exactly 256 finite corrected conditioned binary64 samples for a " +
          "nonconstant tile; no beats are accepted for a constant tile"),
      PortContract("out", PortDirection.Output, restored, frameData,
        "exactly 256 source-order binary32 samples after ordered binary64 " +
          "mean restoration and nearest-even binary32 narrowing"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "one-cycle typed status for malformed extent, nonfinite arithmetic, " +
          "or binary32 overflow; a partial tile is aborted")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "arithmetic-order" -> "binary64-add-then-binary32-rne",
      "output-format" -> ScalarFormat.binary32.canonicalName,
      "sample-count" -> "256",
      "working-format" -> ScalarFormat.binary64.canonicalName),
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
        NumericFieldReference("out", "samples")),
      rejectEnforcement = Some(RejectEnforcement(
        statusOutput = Some("error"))),
      inputDomains = Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("summary", "mean_or_constant_bits"),
          NumericInputDomain.Finite),
        ScopedNumericInputDomain(
          NumericFieldReference("in", "samples"),
          NumericInputDomain.Finite)))))
}
