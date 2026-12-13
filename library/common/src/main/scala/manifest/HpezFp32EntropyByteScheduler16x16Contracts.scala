/*
 * ReMoZ | manifest | HpezFp32EntropyByteScheduler16x16Contracts
 *
 * Strict service contract for HPEZ's compact project Huffman byte boundary.
 * - Methods: implementation, inverse.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict service contract for HPEZ's compact project Huffman byte boundary. */
object HpezFp32EntropyByteScheduler16x16Contracts {
  val serviceIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-entropy-byte-scheduler-16x16")
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-entropy-byte-decoder-16x16")
  val decoderConfigSchema =
    "modularhwcomp.record.hpez-fp32-q2-entropy-byte-decode-config"

  private val core =
    HpezFp32EntropyArtifactScheduler16x16Contracts.service
  private val treeSerializer = CompactHuffmanTreeByteContracts.serializer(
    symbolBits = 16, sampleBits = 16, maxCodeEntries = 256)
  private val entropyPacker =
    MsbHuffmanContracts.msbEntropyBitToByte(4096, frameIdBits = 16)

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val metadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val request = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
  private val response = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.InOrder)
  private val command = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val pulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def input(contract: ModuleContract, name: String): PayloadType =
    contract.inputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no input named $name")).payload
  private def output(contract: ModuleContract, name: String): PayloadType =
    contract.outputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no output named $name")).payload

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    })

  val decoderConfig: PayloadType.Record = record(
    decoderConfigSchema,
    "entropy-bit-count-bits" -> "13",
    "entropy-byte-count-bits" -> "10",
    "frame-id-bits" -> "16",
    "leaf-count-bits" -> "9",
    "max-code-entries" -> "256",
    "max-entropy-bits" -> "4096",
    "max-entropy-bytes" -> "512",
    "sample-count" -> "256",
    "tree-byte-count-bits" -> "10")

  val service: ModuleContract = ModuleContract(
    identity = serviceIdentity,
    displayName = "HPEZ Q2 FP32 compact Huffman byte scheduler",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "descriptor", PortDirection.Input, input(core, "descriptor"),
        metadata,
        "one exact retained 256-index HPEZ frame descriptor"),
      PortContract(
        "dense_in", PortDirection.Input, input(core, "dense_in"),
        response,
        "one exact dense-index response per issued sequential address"),
      PortContract(
        "reuse", PortDirection.Input, input(core, "reuse"), command,
        "matching frame id selects analysis-only completion or byte encoding; " +
          "encoding waits for the accepted entropy-size result"),
      PortContract(
        "release", PortDirection.Input, input(core, "release"), command,
        "matching frame id is held off until the logical byte transaction completes"),
      PortContract(
        "dense_read", PortDirection.Output, output(core, "dense_read"),
        request,
        "sequential addressed reads for build and encoded replay"),
      PortContract(
        "artifact", PortDirection.Output, output(core, "artifact"),
        metadata,
        "retained sparse-Huffman artifact descriptor with HPEZ bounds and side count"),
      PortContract(
        "entropy", PortDirection.Output, output(core, "entropy"),
        frameData,
        "exact bit count that must be accepted before encoded reuse"),
      PortContract(
        "tree_bytes", PortDirection.Output, output(treeSerializer, "out"),
        frameData,
        "compact project tree: one preorder tag per node and little-endian UInt16 leaves"),
      PortContract(
        "entropy_bytes", PortDirection.Output, output(entropyPacker, "out"),
        frameData,
        "MSB-first payload bytes with canonical zero low padding"),
      PortContract(
        "complete", PortDirection.Output, output(core, "complete"), pulse,
        "analysis-only completion or encoded completion delayed until the final " +
          "entropy byte is accepted"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), pulse,
        "one child, serializer, packer, or cross-stage consistency fault; internal " +
          "artifacts are reset and any escaped partial byte frame must be discarded"),
      PortContract(
        "busy", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.busy-flag"), status,
        "high until byte completion and explicit artifact release")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(decoderIdentity),
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-q2-index-huffman",
      "extent" -> "16x16",
      "format-compatibility" ->
        "algorithm-and-reconstruction-matched-project-stream",
      "max-code-bits" -> "16",
      "max-code-entries" -> "256",
      "tree-format" -> "compact-preorder-tag-u16le-v1"))

  private val treeParser = CompactHuffmanTreeByteContracts.parser(
    symbolBits = 16,
    sampleBits = 16,
    maxFrameSymbols = 256,
    maxCodeEntries = 256,
    maxCodeBits = 16,
    frameIdBits = 16)
  private val treeDecoder = MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
    symbolBits = 16,
    maxFrameSymbols = 256,
    maxNodes = 511,
    maxBytes = 512,
    frameIdBits = 16)

  val decoder: ModuleContract = ModuleContract(
    identity = decoderIdentity,
    displayName = "HPEZ Q2 FP32 compact Huffman byte decoder",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "cfg", PortDirection.Input, decoderConfig, command,
        "authoritative frame identity plus leaf, tree-byte, entropy-bit, and " +
          "entropy-byte counts; this fixed profile always decodes 256 indices"),
      PortContract(
        "tree_bytes", PortDirection.Input, input(treeParser, "in"),
        frameData,
        "one exact compact UInt16 preorder tree record"),
      PortContract(
        "entropy_bytes", PortDirection.Input, input(treeDecoder, "in"),
        frameData,
        "one exact MSB-first payload with canonical zero low padding"),
      PortContract(
        "out", PortDirection.Output, output(treeDecoder, "out"),
        frameData,
        "the exact ordered 256-entry UInt16 quantization-index stream"),
      PortContract(
        "complete", PortDirection.Output, output(core, "complete"), pulse,
        "one frame-id pulse coincident with acceptance of the final index"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), pulse,
        "UnsupportedConfig for inconsistent counts or the exact parser/decoder " +
          "fault; escaped partial output must be discarded"),
      PortContract(
        "busy", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.busy-flag"), status,
        "high from valid command acceptance through final index or error")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(serviceIdentity),
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "extent" -> "16x16",
      "format-compatibility" ->
        "algorithm-and-reconstruction-matched-project-stream",
      "max-code-bits" -> "16",
      "max-code-entries" -> "256",
      "tree-format" -> "compact-preorder-tag-u16le-v1"))
}

/** Direct data edges instantiated by the compact HPEZ byte service. */
object HpezFp32EntropyByteScheduler16x16InstanceGraphs {
  val implementationIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-entropy-byte-scheduler-16x16")

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def implementation:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val core = entry(
      "hpez-entropy-artifact",
      HpezFp32EntropyArtifactScheduler16x16Contracts.service)
    val treeSerializer = entry(
      "compact-tree-serializer",
      CompactHuffmanTreeByteContracts.serializer(
        symbolBits = 16, sampleBits = 16, maxCodeEntries = 256))
    val entropyPacker = entry(
      "msb-entropy-packer",
      MsbHuffmanContracts.msbEntropyBitToByte(4096, frameIdBits = 16))

    ModuleInstanceGraph.build(
      implementationIdentity,
      Vector(core, treeSerializer, entropyPacker),
      Vector(
        ModuleInstanceEdge(
          core.identity, "tree", treeSerializer.identity, "in"),
        ModuleInstanceEdge(
          core.identity, "bits", entropyPacker.identity, "in")))
  }

  val inverseIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-entropy-byte-decoder-16x16")

  def inverse:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val parser = entry(
      "compact-tree-parser",
      CompactHuffmanTreeByteContracts.parser(
        symbolBits = 16,
        sampleBits = 16,
        maxFrameSymbols = 256,
        maxCodeEntries = 256,
        maxCodeBits = 16,
        frameIdBits = 16))
    val decoder = entry(
      "streamed-tree-decoder",
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
        symbolBits = 16,
        maxFrameSymbols = 256,
        maxNodes = 511,
        maxBytes = 512,
        frameIdBits = 16))
    ModuleInstanceGraph.build(
      inverseIdentity,
      Vector(parser, decoder),
      Vector(ModuleInstanceEdge(
        parser.identity, "node", decoder.identity, "node")))
  }
}
