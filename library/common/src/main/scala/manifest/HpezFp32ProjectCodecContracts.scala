/*
 * ReMoZ | manifest | HpezFp32ProjectCodecContracts
 *
 * Strict native boundaries for the self-contained HPEZ Q2 project stream.
 * - Methods: compressor, decompressor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict native boundaries for the self-contained HPEZ Q2 project stream. */
object HpezFp32ProjectContainerContracts {
  val builderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-project-container-builder-16x16")
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-project-container-decoder-16x16")
  val preZstdFormatIdentity: String =
    "modularhwcomp.format.hpz1-fp32-q2-16x16-pre-zstd"

  private val samples = PayloadType.Scalar(
    ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat)
  private val bytes =
    PayloadType.Bytes(1, Some(preZstdFormatIdentity))
  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val error = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.Unordered)
  private val busy = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val streamStatus =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyFlag =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  val builder: ModuleContract = ModuleContract(
    identity = builderIdentity,
    displayName = "Self-contained HPEZ Q2 FP32 pre-Zstd container builder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "config", PortDirection.Input,
        HpezFp32PredictiveFrontEnd16x16Contracts.configPayload,
        configuration,
        "one frame id and four positive finite binary64 per-level absolute-error bounds"),
      PortContract(
        "in", PortDirection.Input, samples, frame,
        "exactly 256 finite binary32 samples in row-major 16x16 order"),
      PortContract(
        "out", PortDirection.Output, bytes, frame,
        "one independently decodable HPZ1 frame: fixed validated 72-byte " +
          "header followed by counted compact-tree, MSB-first Huffman, and " +
          "little-endian raw-escape sections"),
      PortContract(
        "error", PortDirection.Output, streamStatus, error,
        "one format, count, storage, entropy, or arithmetic fault pulse; the frame is discarded"),
      PortContract(
        "busy", PortDirection.Output, busyFlag, busy,
        "high while any predictive, artifact, header, or section owner retains the frame")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.AbsoluteErrorBound(
      "anchor exact; each nonanchor reconstruction obeys its configured QoZ Q2 level bound"),
    maxOutputPerInput = None,
    inverse = Some(decoderIdentity),
    reuseScope = ReuseScope.FormatBoundary("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-q2-interpolation-quantization-huffman",
      "extent" -> "16x16",
      "format" -> preZstdFormatIdentity,
      "format-compatibility" -> "project-container-not-upstream-qoz-bytes",
      "header-bytes" -> "72",
      "payload-order" -> "tree-entropy-raw-side"),
    numericOperationPolicy = None)

  val decoder: ModuleContract = ModuleContract(
    identity = decoderIdentity,
    displayName = "Self-contained HPEZ Q2 FP32 pre-Zstd container decoder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, bytes, frame,
        "one canonical HPZ1 byte frame with exact outer and section counts"),
      PortContract(
        "out", PortDirection.Output, samples, frame,
        "exactly 256 row-major reconstructed binary32 values"),
      PortContract(
        "error", PortDirection.Output, streamStatus, error,
        "one header, section, storage, entropy, or arithmetic fault pulse; partial output is discarded"),
      PortContract(
        "busy", PortDirection.Output, busyFlag, busy,
        "high while parsing, buffering, replaying, or reconstructing a frame")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(256),
    inverse = Some(builderIdentity),
    reuseScope = ReuseScope.FormatBoundary("hpez"),
    elaborationParameters = builder.elaborationParameters,
    numericOperationPolicy = None)
}

/** Complete HPEZ Q2 project profile with the retained compressed-Zstd backend. */
object HpezFp32ZstdCodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-zstd-compressor-16x16")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-zstd-decompressor-16x16")

  private val samples = PayloadType.Scalar(
    ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat)
  private val compressed = PayloadType.Bytes(
    1, Some(ZstdCompressedBackendContracts.formatIdentity))
  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val error = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.Unordered)
  private val busy = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val streamStatus =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyFlag =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  val compressor: ModuleContract = ModuleContract(
    identity = compressorIdentity,
    displayName = "Complete HPEZ Q2 FP32 compressed-Zstd compressor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "config", PortDirection.Input,
        HpezFp32PredictiveFrontEnd16x16Contracts.configPayload,
        configuration,
        "one frame id and four positive finite binary64 per-level absolute-error bounds"),
      PortContract(
        "in", PortDirection.Input, samples, frame,
        "exactly 256 finite row-major binary32 samples"),
      PortContract(
        "out", PortDirection.Output, compressed, frame,
        "one independently decodable RFC 8878 frame containing one canonical HPZ1 payload"),
      PortContract(
        "error", PortDirection.Output, streamStatus, error,
        "one HPEZ container or physical Zstd backend fault pulse"),
      PortContract(
        "busy", PortDirection.Output, busyFlag, busy,
        "high while either the HPEZ graph or Zstd backend owns the frame")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = HpezFp32ProjectContainerContracts.builder.correctness,
    maxOutputPerInput = None,
    inverse = Some(decompressorIdentity),
    reuseScope = ReuseScope.FormatBoundary("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-q2-interpolation-quantization-huffman",
      "container" -> HpezFp32ProjectContainerContracts.preZstdFormatIdentity,
      "lossless-backend" -> "amd-vitis-zstd-rfc8878-compressed-32k",
      "source-items" -> "256"),
    numericOperationPolicy = None)

  val decompressor: ModuleContract = ModuleContract(
    identity = decompressorIdentity,
    displayName = "Complete HPEZ Q2 FP32 compressed-Zstd decompressor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, compressed, frame,
        "one RFC 8878 frame emitted by the reciprocal compressor"),
      PortContract(
        "out", PortDirection.Output, samples, frame,
        "exactly 256 bounded row-major reconstructed binary32 samples"),
      PortContract(
        "error", PortDirection.Output, streamStatus, error,
        "one physical Zstd backend or HPZ1 validation/reconstruction fault"),
      PortContract(
        "busy", PortDirection.Output, busyFlag, busy,
        "high while either the Zstd backend or HPEZ inverse owns the frame")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(256),
    inverse = Some(compressorIdentity),
    reuseScope = ReuseScope.FormatBoundary("hpez"),
    elaborationParameters = compressor.elaborationParameters,
    numericOperationPolicy = None)
}

/** Typed two-node composition graphs for the complete compressed profile. */
object HpezFp32ZstdInstanceGraphs {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-zstd-compressor-16x16")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-zstd-decompressor-16x16")

  private def entry(key: String, contract: ModuleContract) =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def compressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val hpez = entry(
      "hpez-container", HpezFp32ProjectContainerContracts.builder)
    val zstd = entry(
      "zstd",
      ZstdCompressedBackendContracts.encoderForRawFormat(
        HpezFp32ProjectContainerContracts.preZstdFormatIdentity))
    ModuleInstanceGraph.build(
      compressorIdentity,
      Vector(hpez, zstd),
      Vector(ModuleInstanceEdge(hpez.identity, "out", zstd.identity, "in")))
  }

  def decompressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val zstd = entry(
      "zstd",
      ZstdCompressedBackendContracts.decoderForRawFormat(
        HpezFp32ProjectContainerContracts.preZstdFormatIdentity))
    val hpez = entry(
      "hpez-container", HpezFp32ProjectContainerContracts.decoder)
    ModuleInstanceGraph.build(
      decompressorIdentity,
      Vector(zstd, hpez),
      Vector(ModuleInstanceEdge(zstd.identity, "out", hpez.identity, "in")))
  }
}
