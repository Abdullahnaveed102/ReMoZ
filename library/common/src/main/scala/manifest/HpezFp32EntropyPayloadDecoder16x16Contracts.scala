/*
 * ReMoZ | manifest | HpezFp32EntropyPayloadDecoder16x16Contracts
 *
 * Strict format boundary for the connected HPEZ compact-payload inverse.
 * - Method: implementation.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict format boundary for the connected HPEZ compact-payload inverse. */
object HpezFp32EntropyPayloadDecoder16x16Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-entropy-payload-decoder-16x16")
  val configSchema =
    "modularhwcomp.record.hpez-fp32-q2-entropy-payload-decode-config-16x16"

  val configPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    configSchema,
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("leaf_count", ScalarFormat.UInt(9)),
      NumericRecordField("tree_byte_count", ScalarFormat.UInt(10)),
      NumericRecordField("entropy_bit_count", ScalarFormat.UInt(13)),
      NumericRecordField("entropy_byte_count", ScalarFormat.UInt(10))) ++
      (1 to 4).map(level => NumericRecordField(
        "level_" + level + "_error_bound_bits", ScalarFormat.binary64)) ++
      Vector(NumericRecordField(
        "unpredictable_count", ScalarFormat.UInt(9))))

  private val entropy = HpezFp32EntropyByteScheduler16x16Contracts.decoder
  private val reconstruction =
    HpezFp32PredictiveReconstructor16x16Contracts.service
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
  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private val error = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.Unordered)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "HPEZ Q2 FP32 16x16 compact entropy-payload decoder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 1),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "config", PortDirection.Input, configPayload, configuration,
        "one atomic command containing exact compact-tree, payload, raw-side, " +
          "and four level-bound counts"),
      PortContract(
        "tree_bytes", PortDirection.Input, input(entropy, "tree_bytes"), frame,
        "one exact compact project preorder tree record"),
      PortContract(
        "entropy_bytes", PortDirection.Input,
        input(entropy, "entropy_bytes"), frame,
        "one exact MSB-first Huffman payload with canonical low padding"),
      PortContract(
        "unpredictable", PortDirection.Input,
        input(reconstruction, "unpredictable"), beat,
        "ordered raw binary32 words captured independently, then addressed " +
          "and replayed exactly for decoded zero indices after both compact " +
          "payload sections are complete"),
      PortContract(
        "out", PortDirection.Output, output(reconstruction, "out"), frame,
        "the complete 256-sample reconstructed tile in row-major order"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), error,
        "one parsing, count, storage, replay, protocol, or arithmetic error; " +
          "all child reservations are reset and any partial output must be " +
          "discarded"),
      PortContract(
        "busy", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.busy-flag"), status,
        "high during compact-payload capture, addressed replay, reconstruction, " +
          "or a one-cycle fault reset")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(256),
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-q2-huffman-and-reconstruction",
      "extent" -> "16x16",
      "format-compatibility" ->
        "algorithm-and-reconstruction-matched-project-stream",
      "tree-format" -> "compact-preorder-tag-u16le-v1"),
    numericOperationPolicy = reconstruction.numericOperationPolicy)
}

/** Buffered entropy/raw-side capture and addressed reconstruction graph. */
object HpezFp32EntropyPayloadDecoder16x16InstanceGraphs {
  val implementationIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-entropy-payload-decoder-16x16")

  def implementation:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val entropy = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "entropy-byte-decoder",
        HpezFp32EntropyByteScheduler16x16Contracts.decoder),
      HpezFp32EntropyByteScheduler16x16Contracts.decoder)
    val storeContract = DenseSideFrameStorageContracts.frameStoreAddressed(
      16, 32, 256, 256, 16, 1, Some(0), useExplicitBlockRam = true)
    val store = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "dense-side-frame-store", storeContract),
      storeContract)
    val replayContract = DenseSideAddressedSymbolReplayContracts.replay(
      16, 32, 256, 256, 16, 1, Some(0))
    val replay = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "addressed-symbol-replay", replayContract),
      replayContract)
    val reconstruction = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "predictive-reconstruction",
        HpezFp32PredictiveReconstructor16x16Contracts.service),
      HpezFp32PredictiveReconstructor16x16Contracts.service)
    ModuleInstanceGraph.build(
      implementationIdentity,
      Vector(entropy, store, replay, reconstruction),
      Vector(
        ModuleInstanceEdge(
          store.identity, "descriptor", replay.identity, "descriptor"),
        ModuleInstanceEdge(
          replay.identity, "dense_read", store.identity, "dense_read"),
        ModuleInstanceEdge(
          store.identity, "dense_out", replay.identity, "dense_in"),
        ModuleInstanceEdge(
          replay.identity, "out", reconstruction.identity, "indices")))
  }
}
