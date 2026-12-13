/*
 * ReMoZ | manifest | MgardFp32TransformContracts
 * Reciprocal strict contracts for the complete six-level MGARD transform.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Reciprocal strict contracts for the complete six-level MGARD transform. */
object MgardFp32TransformContracts {
  val forwardIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-decompose64")
  val inverseIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-recompose64")
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val samples = MgardFp32ProlongationContracts.samples
  private val error = MgardFp32ProlongationContracts.status

  private def contract(
      identity: ModuleIdentity,
      displayName: String,
      inverse: ModuleIdentity,
      direction: String,
      child: ModuleIdentity): ModuleContract = ModuleContract(
    identity = identity,
    displayName = displayName,
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, samples, frame,
        "exactly 64 finite binary32 values in MGARD shuffled hierarchy order"),
      PortContract(
        "out", PortDirection.Output, samples, frame,
        s"exactly 64 values after the complete $direction level schedule"),
      PortContract(
        "error", PortDirection.Output, error, status,
        "typed framing or nested arithmetic error; no partial output frame")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(inverse),
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> s"mgard-1.6.0-$direction-six-level",
      "hierarchy-shapes" -> "2-3-5-9-17-33-64",
      "level-engine" -> child.value,
      "sample-count" -> "64",
      "working-format" -> ScalarFormat.binary32.canonicalName),
    numericOperationPolicy = MgardFp32CorrectionContracts.service.
      numericOperationPolicy)

  val forward: ModuleContract = contract(
    forwardIdentity,
    "MGARD FP32 complete six-level forward transform",
    inverseIdentity,
    "decompose-6-to-1",
    MgardFp32DecomposeLevelContracts.identity)
  val inverse: ModuleContract = contract(
    inverseIdentity,
    "MGARD FP32 complete six-level inverse transform",
    forwardIdentity,
    "recompose-1-to-6",
    MgardFp32RecomposeLevelContracts.identity)
}
