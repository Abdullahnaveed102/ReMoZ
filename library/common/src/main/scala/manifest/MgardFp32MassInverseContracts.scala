/*
 * ReMoZ | manifest | MgardFp32MassInverseContracts
 * Native family contract for MGARD's per-level mass-matrix inverse.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native family contract for MGARD's per-level mass-matrix inverse. */
object MgardFp32MassInverseContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-mass-inverse-level64")
  private val cfgPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.mgard-fp32-hierarchy-level-command",
    Vector(NumericRecordField("level", ScalarFormat.UInt(3))))
  private val samples = PayloadType.Scalar(
    ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat)
  private val cfg = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "MGARD FP32 one-level uniform mass-matrix inverse",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, cfgPayload, cfg,
        "one MGARD hierarchy level in [1,6]"),
      PortContract("in", PortDirection.Input, samples, frame,
        "64 finite shuffled-position values; selected old nodes are gathered " +
          "through the MGARD address map in coordinate row order"),
      PortContract("out", PortDirection.Output, samples, frame,
        "64 values with exact separately rounded MGARD 1.6.0 mass-matrix " +
          "solutions scattered to their shuffled old-node addresses; all " +
          "non-old positions pass through"),
      PortContract("error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), status,
        "typed invalid-level, malformed-frame, pivot, or arithmetic rejection")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-uniform-mass-matrix-inverse",
      "hierarchy-shapes" -> "2-3-5-9-17-33-64",
      "sample-count" -> "64",
      "solver" -> "generic-binary32-thomas",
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
