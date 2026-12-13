/*
 * ReMoZ | manifest | MgardFp32MassRestrictionContracts
 * Strict family contract for exact MGARD mass and restriction scheduling.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict family contract for exact MGARD mass and restriction scheduling. */
object MgardFp32MassRestrictionContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-mass-restriction-level64")
  private val configuration = MgardFp32ProlongationContracts.configuration
  private val samples = MgardFp32ProlongationContracts.samples
  private val status = MgardFp32ProlongationContracts.status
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
    displayName = "MGARD FP32 one-level mass application and restriction",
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
        "the same 64 positions after exact MGARD 1.6.0 mass multiplication " +
          "on the selected mesh and ordered restriction into its old nodes"),
      PortContract(
        "error", PortDirection.Output, status, error,
        "typed rejection of invalid levels, malformed frames, or nonfinite arithmetic")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-mass-then-restriction",
      "hierarchy-shapes" -> "2-3-5-9-17-33-64",
      "row-primitive" -> "generic-binary32-tridiagonal-row-apply",
      "restriction-primitive" -> "generic-binary32-restriction-pair-add",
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
