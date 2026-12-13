/*
 * ReMoZ | manifest | CcsdsBasicSequenceContracts
 *
 * Native contracts for CCSDS Basic multiblock byte encapsulation.
 * - Methods: formatIdentity, formatConfig, parseConfig.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.CcsdsBasicSequenceWidths

/** Native contracts for CCSDS Basic multiblock byte encapsulation. */
object CcsdsBasicSequenceContracts {
  val packerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.ccsds121.basic-sequence-byte-packer")
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.ccsds121.basic-sequence-byte-parser")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.ccsds121.basic-sequence-byte-round-trip")

  val formatConfigSchema =
    "modularhwcomp.record.ccsds121-basic-sequence-format-config"
  val parseConfigSchema =
    "modularhwcomp.record.ccsds121-basic-sequence-parse-config"
  val infoSchema =
    "modularhwcomp.record.ccsds121-basic-sequence-info"
  val bitFrameSchema =
    "modularhwcomp.record.ccsds121-basic-sequence-bit-frame"

  def formatIdentity(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      maxBlocks: Int,
      maxBits: Int,
      frameIdBits: Int): String = {
    val integer = checked(
      format, maxCodes, maxK, maxBlocks, maxBits, frameIdBits)
    s"modularhwcomp.format.ccsds121-basic.${integer.canonicalName}" +
      s".codes-$maxCodes.k-$maxK.blocks-$maxBlocks.bits-$maxBits"
  }

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val blockConfiguration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Block, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val blockPulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Block, OrderingSemantics.InOrder)
  private val frameError = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private def checked(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      maxBlocks: Int,
      maxBits: Int,
      frameIdBits: Int): ScalarFormat.UInt = {
    require(format != null, "CCSDS Basic sequence format cannot be null")
    val integer = format match {
      case value: ScalarFormat.UInt => value
      case _ => throw new IllegalArgumentException(
        "the constrained CCSDS Basic sequence requires unsigned integers")
    }
    CcsdsBasicSequenceWidths.requireParameters(
      maxBlocks, maxBits, frameIdBits)
    modularhwcomp.protocol.CcsdsBasicBlockWidths.requireParameters(
      integer.storageBits, maxCodes, maxK, frameIdBits)
    integer
  }

  private def record(
      schema: String,
      bindings: (String, String)*): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    })

  def formatConfig(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      maxBlocks: Int,
      maxBits: Int,
      frameIdBits: Int): PayloadType.Record = {
    val integer = checked(
      format, maxCodes, maxK, maxBlocks, maxBits, frameIdBits)
    record(
      formatConfigSchema,
      "block-count-bits" ->
        CcsdsBasicSequenceWidths.blockCountBits(maxBlocks).toString,
      "fields" -> "frame-id-block-count",
      "frame-id-bits" -> frameIdBits.toString,
      "max-bits" -> maxBits.toString,
      "max-blocks" -> maxBlocks.toString,
      "source-format" -> integer.canonicalName)
  }

  def parseConfig(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      maxBlocks: Int,
      maxBits: Int,
      frameIdBits: Int): PayloadType.Record = {
    val integer = checked(
      format, maxCodes, maxK, maxBlocks, maxBits, frameIdBits)
    record(
      parseConfigSchema,
      "byte-count-bits" -> CcsdsBasicSequenceWidths.byteCountBits(maxBits).toString,
      "fields" -> "frame-id-block-count-physical-byte-count",
      "frame-id-bits" -> frameIdBits.toString,
      "max-bits" -> maxBits.toString,
      "max-blocks" -> maxBlocks.toString,
      "source-format" -> integer.canonicalName)
  }

  def info(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      maxBlocks: Int,
      maxBits: Int,
      frameIdBits: Int): PayloadType.Record = {
    val integer = checked(
      format, maxCodes, maxK, maxBlocks, maxBits, frameIdBits)
    record(
      infoSchema,
      "fields" -> "frame-id-block-count-logical-bit-count-byte-count",
      "max-bits" -> maxBits.toString,
      "max-blocks" -> maxBlocks.toString,
      "padding-rule" -> "ceil-bit-count-over-eight",
      "source-format" -> integer.canonicalName)
  }

  def sequenceBits(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      maxBlocks: Int,
      maxBits: Int,
      frameIdBits: Int): PayloadType.Record = {
    val integer = checked(
      format, maxCodes, maxK, maxBlocks, maxBits, frameIdBits)
    record(
      bitFrameSchema,
      "bit-order" -> "msb-first",
      "block-alignment" -> "none",
      "final-padding" -> "none-at-bit-boundary",
      "framing" -> "one-start-and-one-end-for-entire-sequence",
      "max-bits" -> maxBits.toString,
      "max-blocks" -> maxBlocks.toString,
      "source-format" -> integer.canonicalName)
  }

  private def parameters(
      format: ScalarFormat.UInt,
      maxCodes: Int,
      maxK: Int,
      maxBlocks: Int,
      maxBits: Int,
      frameIdBits: Int): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> format.canonicalName,
      "frame-id-bits" -> frameIdBits.toString,
      "max-bits" -> maxBits.toString,
      "max-blocks" -> maxBlocks.toString,
      "max-codes" -> maxCodes.toString,
      "max-k" -> maxK.toString)

  def packer(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      maxBlocks: Int = 64,
      maxBits: Int = 65792,
      frameIdBits: Int = 16): ModuleContract = {
    val integer = checked(
      format, maxCodes, maxK, maxBlocks, maxBits, frameIdBits)
    ModuleContract(
      packerIdentity,
      "CCSDS Basic multiblock terminal-padding byte packer",
      ContractSchema.moduleContract17,
      SchemaRevision(1, 0),
      ModuleCategory.FormatEncapsulation,
      InterfaceProfile.FormatBoundary,
      Vector(
        PortContract("cfg", PortDirection.Input,
          formatConfig(integer, maxCodes, maxK, maxBlocks, maxBits, frameIdBits),
          configuration,
          "one frame identity and exact nonzero block count"),
        PortContract("block", PortDirection.Input,
          RawBlockArtifactStoreContracts.blockTag(maxCodes + 1),
          blockConfiguration,
          "one exact sequential full-tag command before each local bit frame"),
        PortContract("in", PortDirection.Input,
          CcsdsBasicBlockContracts.bitFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "one nonempty local Basic frame per block; boundaries are removed"),
        PortContract("out", PortDirection.Output,
          PayloadType.Bytes(1, Some(formatIdentity(integer, maxCodes, maxK, maxBlocks, maxBits, frameIdBits))),
          frameData,
          "one MSB-first byte frame; only the final byte has canonical low zero padding"),
        PortContract("block_complete", PortDirection.Output,
          RawBlockArtifactStoreContracts.blockTag(maxCodes + 1),
          blockPulse,
          "pulse after the block terminal bit enters the generic byte packer"),
        PortContract("info", PortDirection.Output,
          info(integer, maxCodes, maxK, maxBlocks, maxBits, frameIdBits),
          frameMetadata,
          "stable exact logical bit count, physical byte count, block count, and identity"),
        PortContract("error", PortDirection.Output,
          errorPayload, frameError,
          "invalid config/tag/markers or capacity; prior accepted bytes are not rolled back"),
        PortContract("busy", PortDirection.Output,
          busyPayload, status,
          "high through child configuration, block input, final output, and retained info")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      None,
      Some(parserIdentity),
      ReuseScope.FormatBoundary("ccsds121-basic-sequence"),
      parameters(integer, maxCodes, maxK, maxBlocks, maxBits, frameIdBits))
  }

  def parser(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      maxBlocks: Int = 64,
      maxBits: Int = 65792,
      frameIdBits: Int = 16): ModuleContract = {
    val integer = checked(
      format, maxCodes, maxK, maxBlocks, maxBits, frameIdBits)
    ModuleContract(
      parserIdentity,
      "CCSDS Basic multiblock checked byte parser",
      ContractSchema.moduleContract17,
      SchemaRevision(1, 0),
      ModuleCategory.FormatEncapsulation,
      InterfaceProfile.FormatBoundary,
      Vector(
        PortContract("cfg", PortDirection.Input,
          parseConfig(integer, maxCodes, maxK, maxBlocks, maxBits, frameIdBits),
          configuration,
          "one frame identity, block count, and exact nonzero physical byte count"),
        PortContract("block", PortDirection.Input,
          RawBlockArtifactStoreContracts.blockTag(maxCodes + 1),
          blockConfiguration,
          "one exact sequential full-tag command before each block"),
        PortContract("in", PortDirection.Input,
          PayloadType.Bytes(1, Some(formatIdentity(integer, maxCodes, maxK, maxBlocks, maxBits, frameIdBits))),
          frameData,
          "one exact byte frame; nonzero final low padding is rejected"),
        PortContract("parse_cfg", PortDirection.Output,
          CcsdsBasicBlockContracts.parseConfig(
            integer, maxCodes, maxK, frameIdBits),
          configuration,
          "one retained Basic-parser command before any bit of that block"),
        PortContract("out", PortDirection.Output,
          CcsdsBasicBlockContracts.bitFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "local block markers regenerated from the Basic grammar; final logical length is derived without a bit-count side channel"),
        PortContract("block_complete", PortDirection.Output,
          RawBlockArtifactStoreContracts.blockTag(maxCodes + 1),
          blockPulse,
          "pulse when the derived terminal bit of a block transfers"),
        PortContract("info", PortDirection.Output,
          info(integer, maxCodes, maxK, maxBlocks, maxBits, frameIdBits),
          frameMetadata,
          "stable exact validated sequence extent and identity"),
        PortContract("error", PortDirection.Output,
          errorPayload, frameError,
          "invalid config/tag/byte markers/padding/option/derived end; prior blocks are not rolled back"),
        PortContract("busy", PortDirection.Output,
          busyPayload, status,
          "high through byte expansion, per-block configuration, and retained info")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      None,
      Some(packerIdentity),
      ReuseScope.FormatBoundary("ccsds121-basic-sequence"),
      parameters(integer, maxCodes, maxK, maxBlocks, maxBits, frameIdBits))
  }

  private def entry(
      key: String,
      contract: ModuleContract): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def roundTrip(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      maxBlocks: Int = 64,
      maxBits: Int = 65792,
      frameIdBits: Int = 16
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forward = entry("packer", packer(
      format, maxCodes, maxK, maxBlocks, maxBits, frameIdBits))
    val inverse = entry("parser", parser(
      format, maxCodes, maxK, maxBlocks, maxBits, frameIdBits))
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(forward, inverse),
      Vector(ModuleInstanceEdge(
        forward.identity, "out", inverse.identity, "in")))
  }
}
