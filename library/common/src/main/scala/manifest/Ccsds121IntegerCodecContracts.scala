/*
 * ReMoZ | manifest | Ccsds121IntegerCodecContracts
 *
 * Width-indexed native contracts for the unsigned CCSDS-121 Basic family.
 * - Methods: compressorIdentity, decompressorIdentity, roundTripIdentity.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Width-indexed native contracts for the unsigned CCSDS-121 Basic family.
  *
  * Width is an elaboration-time profile parameter. All admitted profiles use
  * 64-sample blocks, RSI=1, MSB-first sequence bytes, adaptive raw/Rice
  * selection, and final-byte zero padding. UInt8 restricts legal Rice options
  * to k=0..7 because every reusable Rice primitive requires k < sampleBits;
  * UInt16 and UInt32 retain the Basic four-bit option range k=0..13.
  */
object Ccsds121IntegerCodecContracts {
  final val MaxCodes = 63
  final val MaxBlocks = 64
  final val FrameIdBits = 16

  private final case class Profile(
      sampleBits: Int,
      sourceFormat: ScalarFormat.UInt,
      maxK: Int,
      maxBits: Int,
      compressorIdentity: ModuleIdentity,
      decompressorIdentity: ModuleIdentity,
      roundTripIdentity: ModuleIdentity)

  private def profile(sampleBits: Int): Profile = {
    require(sampleBits == 8 || sampleBits == 16 || sampleBits == 32,
      "CCSDS-121 native integer contracts support UInt8/UInt16/UInt32")
    val maxK = math.min(13, sampleBits - 1)
    val maxBits =
      MaxBlocks * (4 + sampleBits + MaxCodes * sampleBits)
    val width = s"uint$sampleBits"
    Profile(
      sampleBits,
      ScalarFormat.UInt(sampleBits),
      maxK,
      maxBits,
      ModuleIdentity.requireValid(
        s"modularhwcomp.pipeline.ccsds121.$width-b64-rsi1-compressor"),
      ModuleIdentity.requireValid(
        s"modularhwcomp.pipeline.ccsds121.$width-b64-rsi1-decompressor"),
      ModuleIdentity.requireValid(
        s"modularhwcomp.composition.ccsds121.$width-b64-rsi1-round-trip"))
  }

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

  private def samples(p: Profile): PayloadType.Scalar =
    PayloadType.Scalar(
      p.sourceFormat, lanes = 1, envelope = ScalarEnvelope.FramedSampleBeat)

  private def encoded(p: Profile): PayloadType.Bytes =
    PayloadType.Bytes(1, Some(CcsdsBasicSequenceContracts.formatIdentity(
      p.sourceFormat, MaxCodes, p.maxK, MaxBlocks, p.maxBits, FrameIdBits)))

  private val error =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busy =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private def parameters(p: Profile) =
    ElaborationParameterBinding.canonical(
      "block-samples" -> "64",
      "enabled-basic-options" -> s"split-k0-through-k${p.maxK}-and-raw",
      "format" -> p.sourceFormat.canonicalName,
      "frame-id-bits" -> FrameIdBits.toString,
      "max-blocks" -> MaxBlocks.toString,
      "max-logical-bits" -> p.maxBits.toString,
      "reference-interval-blocks" -> "1",
      "terminal-padding" -> "final-byte-low-zero-only")

  def compressorIdentity(sampleBits: Int): ModuleIdentity =
    profile(sampleBits).compressorIdentity

  def decompressorIdentity(sampleBits: Int): ModuleIdentity =
    profile(sampleBits).decompressorIdentity

  def roundTripIdentity(sampleBits: Int): ModuleIdentity =
    profile(sampleBits).roundTripIdentity

  def compressor(sampleBits: Int): ModuleContract = {
    val p = profile(sampleBits)
    ModuleContract(
      identity = p.compressorIdentity,
      displayName = s"Complete CCSDS-121 UInt${p.sampleBits} Basic compressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input,
          CcsdsBasicSequenceContracts.formatConfig(
            p.sourceFormat, MaxCodes, p.maxK, MaxBlocks, p.maxBits,
            FrameIdBits),
          configuration,
          "one frame identity and one-through-64 exact block count"),
        PortContract("in", PortDirection.Input, samples(p), frameData,
          s"exactly blockCount times 64 UInt${p.sampleBits} samples"),
        PortContract("out", PortDirection.Output, encoded(p), frameData,
          "one constrained CCSDS Basic sequence without inter-block padding"),
        PortContract("info", PortDirection.Output,
          CcsdsBasicSequenceContracts.info(
            p.sourceFormat, MaxCodes, p.maxK, MaxBlocks, p.maxBits,
            FrameIdBits),
          frameMetadata,
          "stable exact block, logical-bit, and physical-byte counts"),
        PortContract("error", PortDirection.Output, error, frameError,
          "one pulse for invalid configuration, framing, arithmetic, or capacity"),
        PortContract("busy", PortDirection.Output, busy, frameStatus,
          "high from command acceptance through final metadata transfer")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(p.decompressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("ccsds121"),
      elaborationParameters = parameters(p))
  }

  def decompressor(sampleBits: Int): ModuleContract = {
    val p = profile(sampleBits)
    ModuleContract(
      identity = p.decompressorIdentity,
      displayName = s"Complete CCSDS-121 UInt${p.sampleBits} Basic decompressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input,
          CcsdsBasicSequenceContracts.parseConfig(
            p.sourceFormat, MaxCodes, p.maxK, MaxBlocks, p.maxBits,
            FrameIdBits),
          configuration,
          "one frame identity, block count, and exact byte count"),
        PortContract("in", PortDirection.Input, encoded(p), frameData,
          "one exact constrained CCSDS byte frame"),
        PortContract("out", PortDirection.Output, samples(p), frameData,
          s"exactly blockCount times 64 reconstructed UInt${p.sampleBits} samples"),
        PortContract("info", PortDirection.Output,
          CcsdsBasicSequenceContracts.info(
            p.sourceFormat, MaxCodes, p.maxK, MaxBlocks, p.maxBits,
            FrameIdBits),
          frameMetadata,
          "stable exact validated block, bit, and byte counts"),
        PortContract("error", PortDirection.Output, error, frameError,
          "one pulse for invalid configuration or malformed encoded input"),
        PortContract("busy", PortDirection.Output, busy, frameStatus,
          "high from command acceptance through final metadata transfer")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(p.compressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("ccsds121"),
      elaborationParameters = parameters(p))
  }

  def roundTrip(
      sampleBits: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val p = profile(sampleBits)
    val forward = compressor(sampleBits)
    val inverse = decompressor(sampleBits)
    val forwardNode = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("compressor", forward), forward)
    val inverseNode = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("decompressor", inverse), inverse)
    ModuleInstanceGraph.build(
      p.roundTripIdentity,
      Vector(forwardNode, inverseNode),
      Vector(ModuleInstanceEdge(
        forwardNode.identity, "out", inverseNode.identity, "in")))
  }
}
