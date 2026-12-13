/*
 * ReMoZ | manifest | MgardFp32DecomposeLevelContracts
 * Strict contract for one exact forward MGARD decomposition level.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict contract for one exact forward MGARD decomposition level. */
object MgardFp32DecomposeLevelContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-decompose-level64")
  private val config = PortSemantics(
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
    displayName = "MGARD FP32 exact one-level forward decomposition",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "cfg", PortDirection.Input,
        MgardFp32ProlongationContracts.configuration, config,
        "one forward hierarchy level in [1,6] before its frame"),
      PortContract(
        "in", PortDirection.Input, MgardFp32ProlongationContracts.samples,
        frame, "exactly 64 finite current coefficients in shuffled hierarchy order"),
      PortContract(
        "out", PortDirection.Output, MgardFp32ProlongationContracts.samples,
        frame, "exactly 64 coefficients after upstream-ordered prolongation, " +
          "new-node residual, and old-node correction operations"),
      PortContract(
        "error", PortDirection.Output, MgardFp32ProlongationContracts.status,
        status, "the first typed configuration, framing, or arithmetic failure")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(ModuleIdentity.requireValid(
      "modularhwcomp.family.mgard.fp32-recompose-level64")),
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-decompose-one-level",
      "correction" -> MgardFp32CorrectionContracts.identity.value,
      "hierarchy-shapes" -> "2-3-5-9-17-33-64",
      "prolongation" -> MgardFp32ProlongationContracts.identity.value,
      "sample-count" -> "64",
      "working-format" -> ScalarFormat.binary32.canonicalName),
    numericOperationPolicy = MgardFp32CorrectionContracts.service.
      numericOperationPolicy)
}
