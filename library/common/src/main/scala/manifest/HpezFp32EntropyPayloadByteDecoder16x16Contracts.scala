/*
 * ReMoZ | manifest | HpezFp32EntropyPayloadByteDecoder16x16Contracts
 *
 * Strict all-byte section boundary immediately below the HPEZ container.
 * - Method: implementation.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict all-byte section boundary immediately below the HPEZ container. */
object HpezFp32EntropyPayloadByteDecoder16x16Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-entropy-payload-byte-decoder-16x16")
  private val child = HpezFp32EntropyPayloadDecoder16x16Contracts.service
  private val sideParser = FixedInt32TransportContracts.parser(256)

  private def input(contract: ModuleContract, name: String): PayloadType =
    contract.inputs.find(_.name == name).getOrElse(
      throw new IllegalArgumentException(
        s"${contract.identity} has no input $name")).payload
  private def output(contract: ModuleContract, name: String): PayloadType =
    contract.outputs.find(_.name == name).getOrElse(
      throw new IllegalArgumentException(
        s"${contract.identity} has no output $name")).payload

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val error = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.Unordered)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "HPEZ Q2 FP32 16x16 all-byte payload decoder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "config", PortDirection.Input, input(child, "config"), configuration,
        "one atomic command shared by the entropy/predictive inverse and the " +
          "counted raw-side parser"),
      PortContract(
        "tree_bytes", PortDirection.Input, input(child, "tree_bytes"), frame,
        "one exact compact preorder tree section"),
      PortContract(
        "entropy_bytes", PortDirection.Input,
        input(child, "entropy_bytes"), frame,
        "one exact MSB-first Huffman payload section"),
      PortContract(
        "unpredictable_bytes", PortDirection.Input,
        input(sideParser, "in"), frame,
        "exactly unpredictable_count little-endian 32-bit raw patterns, with " +
          "one frame marker pair across the complete side section"),
      PortContract(
        "out", PortDirection.Output, output(child, "out"), frame,
        "the exact reconstructed 256-sample row-major FP32 tile"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), error,
        "one child format, count, protocol, or arithmetic error followed by a " +
          "common child reset"),
      PortContract(
        "busy", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.busy-flag"), status,
        "high while either child or common fault recovery owns the frame")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(256),
    inverse = Some(ModuleIdentity.requireValid(
      "modularhwcomp.pipeline.hpez.fp32-q2-entropy-payload-builder-16x16")),
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "extent" -> "16x16",
      "format-compatibility" ->
        "algorithm-and-reconstruction-matched-project-stream",
      "raw-side-format" -> "counted-u32-little-endian"),
    numericOperationPolicy = child.numericOperationPolicy)
}

/** Native nodes; the parent explicitly reshapes the parser's bare word. */
object HpezFp32EntropyPayloadByteDecoder16x16InstanceGraphs {
  val implementationIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-entropy-payload-byte-decoder-16x16")

  def implementation:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val payload = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "entropy-payload-inverse",
        HpezFp32EntropyPayloadDecoder16x16Contracts.service),
      HpezFp32EntropyPayloadDecoder16x16Contracts.service)
    val sideParser = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "raw-side-parser", FixedInt32TransportContracts.parser(256)),
      FixedInt32TransportContracts.parser(256))
    ModuleInstanceGraph.build(
      implementationIdentity,
      Vector(payload, sideParser),
      Vector.empty)
  }
}
