/*
 * ReMoZ | manifest | HpezFp32EntropyPayloadBuilder16x16Contracts
 *
 * Strict connected forward boundary for the three HPEZ project payload sections.
 * - Method: implementation.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict connected forward boundary for the three HPEZ project payload sections. */
object HpezFp32EntropyPayloadBuilder16x16Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-entropy-payload-builder-16x16")
  private val inverseIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-entropy-payload-byte-decoder-16x16")
  private val source = HpezFp32QuantizedArtifactStore16x16Contracts.service
  private val entropy = HpezFp32EntropyByteScheduler16x16Contracts.service
  private val sideSerializer = FixedInt32TransportContracts.serializer(256)

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val metadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val error = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.Unordered)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def input(contract: ModuleContract, name: String): PayloadType =
    contract.inputs.find(_.name == name).getOrElse(
      throw new IllegalArgumentException(
        s"${contract.identity} has no input $name")).payload
  private def output(contract: ModuleContract, name: String): PayloadType =
    contract.outputs.find(_.name == name).getOrElse(
      throw new IllegalArgumentException(
        s"${contract.identity} has no output $name")).payload

  val descriptorPayload: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.hpez-fp32-q2-entropy-payload-descriptor-16x16",
    Vector(
      RecordParameterBinding("entropy-bit-count-bits", "13"),
      RecordParameterBinding("entropy-byte-count-bits", "10"),
      RecordParameterBinding("extent", "16x16"),
      RecordParameterBinding("frame-id-bits", "16"),
      RecordParameterBinding("huffman-count-bits", "9"),
      RecordParameterBinding("level-bound-count", "4"),
      RecordParameterBinding("level-bound-format", "binary64-bits"),
      RecordParameterBinding("sample-count", "256"),
      RecordParameterBinding("side-byte-count-bits", "11"),
      RecordParameterBinding("side-count-bits", "9"),
      RecordParameterBinding("tree-byte-count-bits", "10")))

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "HPEZ Q2 FP32 16x16 connected project payload builder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "config", PortDirection.Input, input(source, "config"),
        configuration,
        "one HPEZ frame id and four positive finite binary64 level bounds"),
      PortContract(
        "in", PortDirection.Input, input(source, "in"), frame,
        "exactly 256 finite FP32 samples in row-major order"),
      PortContract(
        "descriptor", PortDirection.Output, descriptorPayload, metadata,
        "exact tree, entropy, and unpredictable section lengths plus the four " +
          "reconstruction bounds; accepted before any section byte"),
      PortContract(
        "tree_bytes", PortDirection.Output, output(entropy, "tree_bytes"),
        frame,
        "one compact preorder tag and UInt16-leaf section"),
      PortContract(
        "entropy_bytes", PortDirection.Output,
        output(entropy, "entropy_bytes"), frame,
        "one exact MSB-first quantization-index Huffman payload"),
      PortContract(
        "unpredictable_bytes", PortDirection.Output,
        output(sideSerializer, "out"), frame,
        "ordered raw FP32 escape patterns serialized as counted little-endian words"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), error,
        "one child, cross-stage consistency, or release fault followed by a " +
          "common reset; escaped partial sections must be discarded"),
      PortContract(
        "busy", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.busy-flag"), status,
        "high from frame command through acceptance of all bytes and atomic release")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = source.correctness,
    maxOutputPerInput = None,
    inverse = Some(inverseIdentity),
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-q2-interpolation-quantization-huffman",
      "extent" -> "16x16",
      "format-compatibility" ->
        "algorithm-and-reconstruction-matched-project-stream",
      "raw-side-format" -> "counted-u32-little-endian",
      "tree-format" -> "compact-preorder-tag-u16le-v1"),
    numericOperationPolicy = source.numericOperationPolicy)
}

/** Direct native boundaries inside the connected HPEZ forward payload builder. */
object HpezFp32EntropyPayloadBuilder16x16InstanceGraphs {
  val implementationIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-entropy-payload-builder-16x16")

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def implementation:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val source = entry(
      "quantized-artifact-store",
      HpezFp32QuantizedArtifactStore16x16Contracts.service)
    val entropy = entry(
      "entropy-byte-scheduler",
      HpezFp32EntropyByteScheduler16x16Contracts.service)
    val sideSerializer = entry(
      "raw-side-serializer", FixedInt32TransportContracts.serializer(256))
    ModuleInstanceGraph.build(
      implementationIdentity,
      Vector(source, entropy, sideSerializer),
      Vector(
        ModuleInstanceEdge(
          source.identity, "descriptor", entropy.identity, "descriptor"),
        ModuleInstanceEdge(
          entropy.identity, "dense_read", source.identity, "dense_read"),
        ModuleInstanceEdge(
          source.identity, "dense_out", entropy.identity, "dense_in")))
  }
}
