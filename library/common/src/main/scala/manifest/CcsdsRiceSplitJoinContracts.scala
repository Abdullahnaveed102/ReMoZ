/*
 * ReMoZ | manifest | CcsdsRiceSplitJoinContracts
 *
 * Strict native contracts for the reciprocal mapped-value/Rice-field split/join boundary.
 * - Methods: mappedFrame, splitter, joiner.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.RiceFieldWidths

/**
  * Strict native contracts for the reciprocal mapped-value/Rice-field
  * split/join boundary.
  *
  * The mapped input contains residuals only.  An enclosing format controller
  * owns any uncoded reference and supplies the exact code count and k.  Keeping
  * this distinction in the payload schema prevents an accidental direct edge
  * from a reference-plus-residual preprocessor block.
  */
object CcsdsRiceSplitJoinContracts {
  val splitterIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.rice-mapped-value-splitter")
  val joinerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.rice-mapped-value-joiner")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.rice-mapped-value-split-join")

  val mappedFrameSchema = "modularhwcomp.record.rice-mapped-value-frame"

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
    require(format != null, "Rice mapped-value format cannot be null")
    val integer = format match {
      case value: ScalarFormat.UInt => value
      case _ =>
        throw new IllegalArgumentException(
          "Rice mapped-value split/join requires an unsigned integer format")
    }
    RiceFieldWidths.requireParameters(
      integer.storageBits, maxCodes, maxK, frameIdBits)
    integer
  }

  def mappedFrame(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): PayloadType.FramedNumericRecord = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    PayloadType.FramedNumericRecord(
      mappedFrameSchema,
      Vector(NumericRecordField("mapped_value", integer)),
      lanes = 1,
      parameters = Vector(
        RecordParameterBinding("frame-domain", "residuals-only-no-reference"),
        RecordParameterBinding("max-codes", maxCodes.toString),
        RecordParameterBinding("max-k", maxK.toString),
        RecordParameterBinding("source-format", integer.canonicalName)))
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

  def splitter(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): ModuleContract = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    ModuleContract(
      splitterIdentity,
      "Atomic Rice mapped-value quotient/remainder splitter",
      ContractSchema.moduleContract,
      SchemaRevision(1, 0),
      ModuleCategory.BitstreamEntropy,
      InterfaceProfile.FrameTransform,
      Vector(
        PortContract(
          "cfg", PortDirection.Input,
          CcsdsRiceFieldContracts.fieldConfig(
            integer, maxCodes, maxK, frameIdBits),
          frameConfig,
          "one exact residual count, k, and frame identity"),
        PortContract(
          "in", PortDirection.Input,
          mappedFrame(integer, maxCodes, maxK, frameIdBits),
          frameData,
          "exactly codeCount unsigned mapped residuals with canonical markers"),
        PortContract(
          "quotient", PortDirection.Output,
          CcsdsRiceFieldContracts.quotientFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "one q=value>>k for every input; independently stallable after atomic reservation"),
        PortContract(
          "remainder", PortDirection.Output,
          CcsdsRiceFieldContracts.remainderFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "one r=value&(2^k-1) for every input, including canonical zero at k=0"),
        PortContract(
          "error", PortDirection.Output, errorPayload, frameError,
          "UnsupportedConfig or ProtocolViolation pulse; malformed input drains through frameEnd")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      Some(2),
      Some(joinerIdentity),
      ReuseScope.GenericPrimitive,
      parameters(integer, maxCodes, maxK, frameIdBits))
  }

  def joiner(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16
  ): ModuleContract = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    ModuleContract(
      joinerIdentity,
      "Atomic Rice quotient/remainder mapped-value joiner",
      ContractSchema.moduleContract,
      SchemaRevision(1, 0),
      ModuleCategory.BitstreamEntropy,
      InterfaceProfile.FrameTransform,
      Vector(
        PortContract(
          "cfg", PortDirection.Input,
          CcsdsRiceFieldContracts.fieldConfig(
            integer, maxCodes, maxK, frameIdBits),
          frameConfig,
          "the same exact residual count and k used by the splitter"),
        PortContract(
          "quotient", PortDirection.Input,
          CcsdsRiceFieldContracts.quotientFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "one canonical quotient frame paired positionally with remainder"),
        PortContract(
          "remainder", PortDirection.Input,
          CcsdsRiceFieldContracts.remainderFrame(
            integer, maxCodes, maxK, frameIdBits),
          frameData,
          "one canonical remainder frame paired positionally with quotient"),
        PortContract(
          "out", PortDirection.Output,
          mappedFrame(integer, maxCodes, maxK, frameIdBits),
          frameData,
          "one exact (q<<k)|r mapped residual per pair"),
        PortContract(
          "error", PortDirection.Output, errorPayload, frameError,
          "UnsupportedConfig, ProtocolViolation, or ArithmeticOverflow pulse; malformed branches drain independently")),
      StateScope.Frame,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      Some(1),
      Some(splitterIdentity),
      ReuseScope.GenericPrimitive,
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
      "splitter", splitter(format, maxCodes, maxK, frameIdBits))
    val inverse = entry(
      "joiner", joiner(format, maxCodes, maxK, frameIdBits))
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(forward, inverse),
      Vector(
        ModuleInstanceEdge(
          forward.identity, "quotient", inverse.identity, "quotient"),
        ModuleInstanceEdge(
          forward.identity, "remainder", inverse.identity, "remainder")))
  }
}
