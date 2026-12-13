/*
 * ReMoZ | manifest | MgardFp32ProlongationContracts
 * Strict native contract for the selected MGARD per-level prolongation.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contract for the selected MGARD per-level prolongation. */
object MgardFp32ProlongationContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-prolongation-level64")
  val configuration: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.mgard-fp32-hierarchy-level-command",
    Vector(NumericRecordField("level", ScalarFormat.UInt(3))))
  val samples: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary32, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  val status: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.stream-status")

  private val config = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val error = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "MGARD FP32 exact one-level prolongation over 64 positions",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "cfg", PortDirection.Input, configuration, config,
        "one hierarchy level in [1,6], accepted before its data frame"),
      PortContract(
        "in", PortDirection.Input, samples, frame,
        "exactly 64 finite binary32 values in MGARD shuffled-address order"),
      PortContract(
        "out", PortDirection.Output, samples, frame,
        "the same 64 positions after exact MGARD 1.6.0 coordinate-aware " +
          "prolongation at the selected level; non-new positions are bit-exact"),
      PortContract(
        "error", PortDirection.Output, status, error,
        "UnsupportedConfig for an invalid level, ProtocolViolation for a " +
          "malformed frame, or ArithmeticOverflow for an invalid arithmetic result")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-tensor-prolongation-addition",
      "hierarchy-shapes" -> "2-3-5-9-17-33-64",
      "sample-count" -> "64",
      "working-format" -> ScalarFormat.binary32.canonicalName),
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.PreserveDistinct,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "samples")),
      rejectEnforcement = Some(RejectEnforcement(
        statusOutput = Some("error"))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("in", "samples"),
        NumericInputDomain.Finite)))))
}
