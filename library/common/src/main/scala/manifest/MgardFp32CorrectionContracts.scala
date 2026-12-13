/*
 * ReMoZ | manifest | MgardFp32CorrectionContracts
 * Strict contract for the composed MGARD correction operator.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict contract for the composed MGARD correction operator. */
object MgardFp32CorrectionContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.mgard.fp32-correction-level64")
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
    displayName = "MGARD FP32 complete one-level correction operator",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.PredictionStatistics,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "cfg", PortDirection.Input,
        MgardFp32ProlongationContracts.configuration, config,
        "one hierarchy level in [1,6], accepted before its frame"),
      PortContract(
        "in", PortDirection.Input, MgardFp32ProlongationContracts.samples,
        frame, "exactly 64 finite binary32 values in shuffled-address order"),
      PortContract(
        "out", PortDirection.Output, MgardFp32ProlongationContracts.samples,
        frame, "mass times input, restricted to old nodes, then multiplied by " +
          "the old-mesh inverse mass matrix; all other positions pass through"),
      PortContract(
        "error", PortDirection.Output, MgardFp32ProlongationContracts.status,
        status, "the first typed child configuration, protocol, or arithmetic error")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-mass-restrict-mass-inverse",
      "first-stage" -> MgardFp32MassRestrictionContracts.identity.value,
      "second-stage" -> MgardFp32MassInverseContracts.identity.value,
      "sample-count" -> "64",
      "working-format" -> ScalarFormat.binary32.canonicalName),
    numericOperationPolicy = MgardFp32MassRestrictionContracts.service.
      numericOperationPolicy)
}
