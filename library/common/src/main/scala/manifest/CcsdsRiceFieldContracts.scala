/*
 * ReMoZ | manifest | CcsdsRiceFieldContracts
 *
 * Native public contracts for reciprocal MSB-first Rice quotient/remainder field codecs.
 * - Methods: fieldConfig, quotientFrame, remainderFrame.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.RiceFieldWidths

/**
  * Native public contracts for reciprocal MSB-first Rice quotient/remainder
  * field codecs.
  *
  * The quotient and remainder streams are intentionally distinct typed
  * records. A parent must split mapped values, replay all quotients before all
  * remainders, and later join both decoded streams. Equal UInt widths alone do
  * not make either field interchangeable with a mapped residual.
  */
object CcsdsRiceFieldContracts {
  val unaryEncoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.rice-unary-quotient-encoder")
  val unaryDecoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.rice-unary-quotient-decoder")
  val remainderEncoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.rice-fixed-remainder-encoder")
  val remainderDecoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.rice-fixed-remainder-decoder")
  val unaryRoundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.rice-unary-quotient-round-trip")
  val remainderRoundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.rice-fixed-remainder-round-trip")

  val fieldConfigSchema = "modularhwcomp.record.rice-field-frame-config"
  val unaryInfoSchema = "modularhwcomp.record.rice-unary-frame-info"
  val remainderInfoSchema = "modularhwcomp.record.rice-remainder-frame-info"
  val quotientSchema = "modularhwcomp.record.rice-quotient-frame"
  val remainderSchema = "modularhwcomp.record.rice-remainder-frame"

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)
  private val frameConfig = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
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
  ): ScalarFormat.IntegerFormat = {
    require(format != null, "Rice field format cannot be null")
    val integer = format match {
      case value: ScalarFormat.UInt => value
      case _: ScalarFormat.SInt =>
        throw new IllegalArgumentException(
          "Rice quotient/remainder fields require unsigned integers")
      case _ =>
        throw new IllegalArgumentException(
          "Rice quotient/remainder fields require unsigned integers")
    }
    RiceFieldWidths.requireParameters(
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

  def fieldConfig(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(
      fieldConfigSchema,
      "code-count-bits" -> RiceFieldWidths.countBits(maxCodes).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "k-bits" -> RiceFieldWidths.kBits(maxK).toString,
      "max-codes" -> maxCodes.toString,
      "max-k" -> maxK.toString,
      "source-format" -> integer.canonicalName)
  }

  def quotientFrame(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int = 16
  ): PayloadType.FramedNumericRecord = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    PayloadType.FramedNumericRecord(
      quotientSchema,
      Vector(NumericRecordField("quotient", integer)),
      lanes = 1,
      parameters = Vector(
        RecordParameterBinding("domain", "zero-through-floor-max-code-shr-k"),
        RecordParameterBinding("max-codes", maxCodes.toString),
        RecordParameterBinding("max-k", maxK.toString)))
  }

  def remainderFrame(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int = 16
  ): PayloadType.FramedNumericRecord = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    PayloadType.FramedNumericRecord(
      remainderSchema,
      Vector(NumericRecordField("remainder", integer)),
      lanes = 1,
      parameters = Vector(
        RecordParameterBinding("domain", "zero-through-two-pow-k-minus-one"),
        RecordParameterBinding("max-codes", maxCodes.toString),
        RecordParameterBinding("max-k", maxK.toString)))
  }

  def unaryBitFrame(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    val maxBits = BigInt(maxCodes) << integer.storageBits
    record(
      MsbHuffmanContracts.entropyBitFrameSchema,
      "bit-order" -> "msb-first",
      "bits-per-beat" -> "1",
      "framing" -> "start-end-markers",
      "max-bits" -> maxBits.toString)
  }

  def remainderBitFrame(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    checked(format, maxCodes, maxK, frameIdBits)
    record(
      MsbHuffmanContracts.entropyBitFrameSchema,
      "bit-order" -> "msb-first",
      "bits-per-beat" -> "1",
      "framing" -> "start-end-markers",
      "max-bits" -> (BigInt(maxCodes) * maxK).toString)
  }

  def unaryInfo(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(
      unaryInfoSchema,
      "bit-count-bits" ->
        RiceFieldWidths.unaryBitCountBits(
          integer.storageBits, maxCodes).toString,
      "code-count-bits" -> RiceFieldWidths.countBits(maxCodes).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "k-bits" -> RiceFieldWidths.kBits(maxK).toString)
  }

  def remainderInfo(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int = 16
  ): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(
      remainderInfoSchema,
      "bit-count-bits" ->
        RiceFieldWidths.remainderBitCountBits(maxCodes, maxK).toString,
      "code-count-bits" -> RiceFieldWidths.countBits(maxCodes).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "k-bits" -> RiceFieldWidths.kBits(maxK).toString,
      "source-format" -> integer.canonicalName)
  }

  private def parameters(
      format: ScalarFormat.IntegerFormat,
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

  def unaryEncoder(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): ModuleContract = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    ModuleContract(
      unaryEncoderIdentity,
      "Bounded MSB-first Rice unary quotient encoder",
      ContractSchema.moduleContract,
      SchemaRevision(1, 0),
      ModuleCategory.BitstreamEntropy,
      InterfaceProfile.FrameTransform,
      Vector(
        PortContract("cfg", PortDirection.Input,
          fieldConfig(integer, maxCodes, maxK, frameIdBits), frameConfig,
          "one valid codeCount, k, and frame identity; invalid commands are rejected"),
        PortContract("in", PortDirection.Input,
          quotientFrame(integer, maxCodes, maxK, frameIdBits), frameData,
          "one canonical quotient per beat, exactly codeCount beats; q must not exceed floor((2^n-1)/2^k)"),
        PortContract("out", PortDirection.Output,
          unaryBitFrame(integer, maxCodes, maxK, frameIdBits), frameData,
          "q zero bits then one per quotient, with no inter-code padding and exact frame markers"),
        PortContract("info", PortDirection.Output,
          unaryInfo(integer, maxCodes, maxK, frameIdBits), frameMetadata,
          "stable exact frameId, codeCount, k, and transferred bitCount; held until accepted"),
        PortContract("error", PortDirection.Output, errorPayload, frameError,
          "UnsupportedConfig, ProtocolViolation, or ArithmeticOverflow pulse; partial malformed input drains through frameEnd")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(unaryDecoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters =
        parameters(integer, maxCodes, maxK, frameIdBits))
  }

  def unaryDecoder(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): ModuleContract = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    ModuleContract(
      unaryDecoderIdentity,
      "Bounded MSB-first Rice unary quotient decoder",
      ContractSchema.moduleContract,
      SchemaRevision(1, 0),
      ModuleCategory.BitstreamEntropy,
      InterfaceProfile.FrameTransform,
      Vector(
        PortContract("cfg", PortDirection.Input,
          fieldConfig(integer, maxCodes, maxK, frameIdBits), frameConfig,
          "the exact quotient count and k-domain parsed from the parent block"),
        PortContract("in", PortDirection.Input,
          unaryBitFrame(integer, maxCodes, maxK, frameIdBits), frameData,
          "one unpadded unary bit per beat; the last configured terminator must carry frameEnd"),
        PortContract("out", PortDirection.Output,
          quotientFrame(integer, maxCodes, maxK, frameIdBits), frameData,
          "one exact quotient for every terminating one; the affected code is withheld on malformed input"),
        PortContract("error", PortDirection.Output, errorPayload, frameError,
          "UnsupportedConfig, ProtocolViolation, or ArithmeticOverflow pulse; partial malformed input drains through frameEnd")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      Some(1),
      Some(unaryEncoderIdentity),
      ReuseScope.GenericPrimitive,
      parameters(integer, maxCodes, maxK, frameIdBits))
  }

  def remainderEncoder(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): ModuleContract = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    ModuleContract(
      remainderEncoderIdentity,
      "Bounded MSB-first fixed-k Rice remainder encoder",
      ContractSchema.moduleContract,
      SchemaRevision(1, 0),
      ModuleCategory.BitstreamEntropy,
      InterfaceProfile.FrameTransform,
      Vector(
        PortContract("cfg", PortDirection.Input,
          fieldConfig(integer, maxCodes, maxK, frameIdBits), frameConfig,
          "one valid codeCount, k, and frame identity"),
        PortContract("in", PortDirection.Input,
          remainderFrame(integer, maxCodes, maxK, frameIdBits), frameData,
          "one canonical low-k remainder per beat; every upper bit must be zero"),
        PortContract("out", PortDirection.Output,
          remainderBitFrame(integer, maxCodes, maxK, frameIdBits), frameData,
          "exactly k bits per code, most significant active bit first; k=0 emits no data frame"),
        PortContract("info", PortDirection.Output,
          remainderInfo(integer, maxCodes, maxK, frameIdBits), frameMetadata,
          "stable exact size metadata, including bitCount zero for k=0"),
        PortContract("error", PortDirection.Output, errorPayload, frameError,
          "UnsupportedConfig, ProtocolViolation, or ArithmeticOverflow pulse; partial malformed input drains through frameEnd")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      Some(maxK),
      Some(remainderDecoderIdentity),
      ReuseScope.GenericPrimitive,
      parameters(integer, maxCodes, maxK, frameIdBits))
  }

  def remainderDecoder(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): ModuleContract = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    ModuleContract(
      remainderDecoderIdentity,
      "Bounded MSB-first fixed-k Rice remainder decoder",
      ContractSchema.moduleContract,
      SchemaRevision(1, 0),
      ModuleCategory.BitstreamEntropy,
      InterfaceProfile.FrameTransform,
      Vector(
        PortContract("cfg", PortDirection.Input,
          fieldConfig(integer, maxCodes, maxK, frameIdBits), frameConfig,
          "the exact codeCount and k parsed from the parent block"),
        PortContract("in", PortDirection.Input,
          remainderBitFrame(integer, maxCodes, maxK, frameIdBits), frameData,
          "exactly codeCount times k MSB-first bits; unused for the k=0 empty payload"),
        PortContract("out", PortDirection.Output,
          remainderFrame(integer, maxCodes, maxK, frameIdBits), frameData,
          "one exact right-justified remainder per code; k=0 generates canonical zero codes from configuration"),
        PortContract("error", PortDirection.Output, errorPayload, frameError,
          "UnsupportedConfig or ProtocolViolation pulse; partial malformed input drains through frameEnd")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      Some(1),
      Some(remainderEncoderIdentity),
      ReuseScope.GenericPrimitive,
      parameters(integer, maxCodes, maxK, frameIdBits))
  }

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract), contract)

  private def roundTrip(
      identity: ModuleIdentity,
      encoder: ModuleContract,
      decoder: ModuleContract
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forward = entry("encoder", encoder)
    val inverse = entry("decoder", decoder)
    ModuleInstanceGraph.build(
      identity,
      Vector(forward, inverse),
      Vector(ModuleInstanceEdge(
        forward.identity, "out", inverse.identity, "in")))
  }

  def unaryRoundTrip(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    roundTrip(
      unaryRoundTripIdentity,
      unaryEncoder(format, maxCodes, maxK, frameIdBits),
      unaryDecoder(format, maxCodes, maxK, frameIdBits))

  def remainderRoundTrip(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    roundTrip(
      remainderRoundTripIdentity,
      remainderEncoder(format, maxCodes, maxK, frameIdBits),
      remainderDecoder(format, maxCodes, maxK, frameIdBits))
}
