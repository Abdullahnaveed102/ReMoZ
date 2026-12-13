/*
 * ReMoZ | manifest | Ccsds121UInt16CodecContracts
 *
 * Native complete-codec contracts for CCSDS121-U16-B64-RSI1-SPLIT.
 * - Methods: compressor, decompressor, roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Native complete-codec contracts for CCSDS121-U16-B64-RSI1-SPLIT. */
object Ccsds121UInt16CodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.ccsds121.uint16-b64-rsi1-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.ccsds121.uint16-b64-rsi1-decompressor")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.ccsds121.uint16-b64-rsi1-round-trip")

  final val MaxCodes = 63
  final val MaxK = 13
  final val MaxBlocks = 64
  final val MaxBits = 65792
  final val FrameIdBits = 16
  val sourceFormat: ScalarFormat.UInt = ScalarFormat.UInt(16)

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameError = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private val samples = PayloadType.Scalar(
    sourceFormat, lanes = 1, envelope = ScalarEnvelope.FramedSampleBeat)
  private val encoded = PayloadType.Bytes(1, Some(
    CcsdsBasicSequenceContracts.formatIdentity(
      sourceFormat, MaxCodes, MaxK, MaxBlocks, MaxBits, FrameIdBits)))
  private val error = PayloadType.Record("modularhwcomp.record.stream-status")
  private val busy = PayloadType.Record("modularhwcomp.record.busy-flag")

  private val parameters = ElaborationParameterBinding.canonical(
    "block-samples" -> "64",
    "enabled-basic-options" -> "split-k0-through-k13-and-raw",
    "format" -> sourceFormat.canonicalName,
    "frame-id-bits" -> FrameIdBits.toString,
    "max-blocks" -> MaxBlocks.toString,
    "max-logical-bits" -> MaxBits.toString,
    "reference-interval-blocks" -> "1",
    "terminal-padding" -> "final-byte-low-zero-only")

  def compressor: ModuleContract = ModuleContract(
    identity = compressorIdentity,
    displayName = "Complete CCSDS-121 UInt16 Basic compressor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract("cfg", PortDirection.Input,
        CcsdsBasicSequenceContracts.formatConfig(
          sourceFormat, MaxCodes, MaxK, MaxBlocks, MaxBits, FrameIdBits),
        configuration,
        "one frame identity and one-through-64 exact block count; the source extent is blockCount times 64"),
      PortContract("in", PortDirection.Input, samples, frameData,
        "exactly blockCount times 64 UInt16 samples; one global frameStart/frameEnd pair and no partial final block"),
      PortContract("out", PortDirection.Output, encoded, frameData,
        "one standards-decodable constrained CCSDS Basic byte sequence with no inter-block padding"),
      PortContract("info", PortDirection.Output,
        CcsdsBasicSequenceContracts.info(
          sourceFormat, MaxCodes, MaxK, MaxBlocks, MaxBits, FrameIdBits),
        frameMetadata,
        "stable exact block, logical-bit, and physical-byte counts after every selected block is retired"),
      PortContract("error", PortDirection.Output, error, frameError,
        "one pulse for invalid configuration, source framing, child protocol, arithmetic, or capacity failure; prior bytes are not rolled back"),
      PortContract("busy", PortDirection.Output, busy, frameStatus,
        "high from command acceptance through final metadata transfer")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(decompressorIdentity),
    reuseScope = ReuseScope.PipelineRecipe("ccsds121"),
    elaborationParameters = parameters)

  def decompressor: ModuleContract = ModuleContract(
    identity = decompressorIdentity,
    displayName = "Complete CCSDS-121 UInt16 Basic decompressor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract("cfg", PortDirection.Input,
        CcsdsBasicSequenceContracts.parseConfig(
          sourceFormat, MaxCodes, MaxK, MaxBlocks, MaxBits, FrameIdBits),
        configuration,
        "one frame identity, one-through-64 block count, and exact nonzero physical byte count"),
      PortContract("in", PortDirection.Input, encoded, frameData,
        "one exact constrained CCSDS byte frame; unsupported options, truncation, extra bytes, and nonzero terminal padding are rejected"),
      PortContract("out", PortDirection.Output, samples, frameData,
        "exactly blockCount times 64 reconstructed UInt16 samples with one global frame boundary"),
      PortContract("info", PortDirection.Output,
        CcsdsBasicSequenceContracts.info(
          sourceFormat, MaxCodes, MaxK, MaxBlocks, MaxBits, FrameIdBits),
        frameMetadata,
        "stable exact validated block, logical-bit, and physical-byte counts after reconstruction drains"),
      PortContract("error", PortDirection.Output, error, frameError,
        "one pulse for invalid configuration or malformed/unsupported encoded input; prior samples are not rolled back"),
      PortContract("busy", PortDirection.Output, busy, frameStatus,
        "high from command acceptance through final reconstructed metadata transfer")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(compressorIdentity),
    reuseScope = ReuseScope.PipelineRecipe("ccsds121"),
    elaborationParameters = parameters)

  /** Exact encoded-byte edge between the independently commanded pair. */
  def roundTrip: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val compressorNode = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("compressor", compressor),
      compressor)
    val decompressorNode = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("decompressor", decompressor),
      decompressor)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(compressorNode, decompressorNode),
      Vector(ModuleInstanceEdge(
        compressorNode.identity, "out", decompressorNode.identity, "in")))
  }
}
