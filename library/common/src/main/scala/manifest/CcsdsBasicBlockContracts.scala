/*
 * ReMoZ | manifest | CcsdsBasicBlockContracts
 *
 * Native family-format contracts for the constrained CCSDS 121 Basic block.
 * - Methods: formatConfig, parseConfig, header.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.CcsdsBasicBlockWidths

/** Native family-format contracts for the constrained CCSDS 121 Basic block. */
object CcsdsBasicBlockContracts {
  val formatterIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.ccsds121.basic-block-formatter")
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.ccsds121.basic-block-parser")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.ccsds121.basic-block-format-round-trip")

  val formatConfigSchema =
    "modularhwcomp.record.ccsds121-basic-block-format-config"
  val parseConfigSchema =
    "modularhwcomp.record.ccsds121-basic-block-parse-config"
  val headerSchema =
    "modularhwcomp.record.ccsds121-basic-block-header"
  val infoSchema =
    "modularhwcomp.record.ccsds121-basic-block-info"
  val bitFrameSchema =
    "modularhwcomp.record.ccsds121-basic-block-bit-frame"

  private val configuration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)
  private val frameMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)
  private val frameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

  private def checked(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int
  ): ScalarFormat.UInt = {
    require(format != null, "CCSDS Basic format cannot be null")
    val integer = format match {
      case value: ScalarFormat.UInt => value
      case _ =>
        throw new IllegalArgumentException(
          "the constrained CCSDS Basic format requires unsigned integers")
    }
    CcsdsBasicBlockWidths.requireParameters(
      integer.storageBits, maxCodes, maxK, frameIdBits)
    integer
  }

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    })

  def formatConfig(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(
      formatConfigSchema,
      "fields" -> "frame-id-code-count-raw-k-reference",
      "frame-id-bits" -> frameIdBits.toString,
      "max-codes" -> maxCodes.toString,
      "max-k" -> maxK.toString,
      "raw-k-rule" -> "zero",
      "source-format" -> integer.canonicalName)
  }

  def parseConfig(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(
      parseConfigSchema,
      "fields" -> "frame-id-code-count",
      "frame-id-bits" -> frameIdBits.toString,
      "max-codes" -> maxCodes.toString,
      "source-format" -> integer.canonicalName)
  }

  def header(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(
      headerSchema,
      "fields" -> "frame-id-code-count-raw-k-reference",
      "frame-id-bits" -> frameIdBits.toString,
      "max-codes" -> maxCodes.toString,
      "max-k" -> maxK.toString,
      "source-format" -> integer.canonicalName)
  }

  def info(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(
      infoSchema,
      "fields" -> "frame-id-code-count-raw-k-valid-bits",
      "source-format" -> integer.canonicalName,
      "valid-bit-count-bits" ->
        CcsdsBasicBlockWidths.validBitCountBits(
          integer.storageBits, maxCodes, maxK).toString)
  }

  def bitFrame(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    val maximumBits =
      (BigInt(4 + integer.storageBits) +
        ((BigInt(maxCodes) << integer.storageBits) +
          BigInt(maxCodes) * maxK).max(
          BigInt(maxCodes) * integer.storageBits))
    record(
      bitFrameSchema,
      "bit-order" -> "msb-first",
      "bits-per-beat" -> "1",
      "final-padding-owner" -> "enclosing-sequence-byte-packer",
      "grammar" ->
        "option4-reference-all-unary-all-remainder-or-option15-reference-raw",
      "max-bits" -> maximumBits.toString,
      "source-format" -> integer.canonicalName)
  }

  private def parameters(
      format: ScalarFormat.UInt,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> format.canonicalName,
      "frame-id-bits" -> frameIdBits.toString,
      "lanes" -> "1",
      "max-codes" -> maxCodes.toString,
      "max-k" -> maxK.toString)

  def formatter(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): ModuleContract = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    ModuleContract(
      formatterIdentity,
      "Constrained CCSDS 121 Basic block formatter",
      ContractSchema.moduleContract,
      SchemaRevision(1, 0),
      ModuleCategory.BitstreamEntropy,
      InterfaceProfile.FrameTransform,
      Vector(
        PortContract(
          "cfg", PortDirection.Input,
          formatConfig(integer, maxCodes, maxK, frameIdBits),
          configuration,
          "one selected raw or split option, exact residual count, reference, and identity"),
        PortContract(
          "raw", PortDirection.Input,
          CcsdsRiceSplitJoinContracts.mappedFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "raw-mode mapped residuals only; quiescent in split mode"),
        PortContract(
          "unary", PortDirection.Input,
          CcsdsRiceFieldContracts.unaryBitFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "complete quotient field before any remainder; quiescent in raw mode"),
        PortContract(
          "remainder", PortDirection.Input,
          CcsdsRiceFieldContracts.remainderBitFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "complete fixed-k field after unary; absent for k=0 and quiescent in raw mode"),
        PortContract(
          "out", PortDirection.Output,
          bitFrame(integer, maxCodes, maxK, frameIdBits),
          frameData,
          "exact option/reference/payload block bits with no inserted padding"),
        PortContract(
          "info", PortDirection.Output,
          info(integer, maxCodes, maxK, frameIdBits),
          frameMetadata,
          "stable exact block identity, mode, k, count, and valid-bit extent"),
        PortContract(
          "error", PortDirection.Output, errorPayload, frameError,
          "UnsupportedConfig or ProtocolViolation pulse; malformed selected input drains through its field end")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      None,
      Some(parserIdentity),
      ReuseScope.FormatBoundary("ccsds121-basic"),
      parameters(integer, maxCodes, maxK, frameIdBits))
  }

  def parser(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): ModuleContract = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    ModuleContract(
      parserIdentity,
      "Constrained CCSDS 121 Basic block parser",
      ContractSchema.moduleContract,
      SchemaRevision(1, 0),
      ModuleCategory.BitstreamEntropy,
      InterfaceProfile.FrameTransform,
      Vector(
        PortContract(
          "cfg", PortDirection.Input,
          parseConfig(integer, maxCodes, maxK, frameIdBits),
          configuration,
          "one externally known residual count and block identity"),
        PortContract(
          "in", PortDirection.Input,
          bitFrame(integer, maxCodes, maxK, frameIdBits),
          frameData,
          "one exact Basic block bit frame; canonical final padding is outside this boundary"),
        PortContract(
          "header", PortDirection.Output,
          header(integer, maxCodes, maxK, frameIdBits),
          frameMetadata,
          "stable parsed mode, k, reference, count, and identity published before payload"),
        PortContract(
          "raw", PortDirection.Output,
          CcsdsRiceSplitJoinContracts.mappedFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "exact raw mapped values for option 15 only"),
        PortContract(
          "unary", PortDirection.Output,
          CcsdsRiceFieldContracts.unaryBitFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "self-framed unary field for the existing Rice decoder"),
        PortContract(
          "remainder", PortDirection.Output,
          CcsdsRiceFieldContracts.remainderBitFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "self-framed remainder field for the existing Rice decoder; absent for k=0"),
        PortContract(
          "error", PortDirection.Output, errorPayload, frameError,
          "UnsupportedConfig or ProtocolViolation pulse; an unsupported or malformed block drains through physical frameEnd")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      None,
      Some(formatterIdentity),
      ReuseScope.FormatBoundary("ccsds121-basic"),
      parameters(integer, maxCodes, maxK, frameIdBits))
  }

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def roundTrip(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forward = entry(
      "formatter", formatter(format, maxCodes, maxK, frameIdBits))
    val inverse = entry(
      "parser", parser(format, maxCodes, maxK, frameIdBits))
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(forward, inverse),
      Vector(ModuleInstanceEdge(
        forward.identity, "out", inverse.identity, "in")))
  }
}
