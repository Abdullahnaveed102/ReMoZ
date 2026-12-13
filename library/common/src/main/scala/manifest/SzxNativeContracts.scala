/*
 * ReMoZ | manifest | SzxNativeContracts
 *
 * Native typed contracts for the bounded unsigned ZXI1/SZx format.
 * - Methods: frameFormatIdentity, blockFormatIdentity, offsetBlockSerializer.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native typed contracts for the bounded unsigned ZXI1/SZx format.
  *
  * Reusable block scheduling, min/max, rounded-step quantization, fixed-width
  * unpacking, dequantization, and byte-width adaptation keep their generic
  * identities. This object describes only the ZXI1 byte grammar and complete
  * codec boundaries, so format and controller behavior are not miscounted as
  * reusable library modules.
  */
object SzxNativeContracts {
  val offsetBlockSerializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.szx.offset-block-serializer"
  )
  val blockParserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.szx.block-parser"
  )
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.szx.compressor"
  )
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.szx.decompressor"
  )

  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val configuration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val frameStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val errorStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private def requireProfile(
      format: ScalarFormat,
      maxBlockSize: Int,
      busBytes: Option[Int] = None
  ): ScalarFormat.UInt = {
    require(format != null, "SZx scalar format cannot be null")
    val unsigned = format match {
      case value: ScalarFormat.UInt => value
      case _ => throw new IllegalArgumentException(
        s"SZx requires unsigned integer samples, not ${format.canonicalName}"
      )
    }
    require(
      Set(8, 16, 32).contains(unsigned.bits),
      "SZx supports UInt8, UInt16, or UInt32"
    )
    require(maxBlockSize >= 1, "SZx maximum block size must be positive")
    busBytes.foreach(width =>
      require(width >= 1, "SZx byte-bus width must be positive"))
    unsigned
  }

  def frameFormatIdentity(
      format: ScalarFormat,
      maxBlockSize: Int
  ): String = {
    val checked = requireProfile(format, maxBlockSize)
    s"modularhwcomp.format.zxi1.${checked.canonicalName}.block-$maxBlockSize"
  }

  def blockFormatIdentity(
      format: ScalarFormat,
      maxBlockSize: Int
  ): String = {
    val checked = requireProfile(format, maxBlockSize)
    s"modularhwcomp.format.zxi1-block.${checked.canonicalName}.block-$maxBlockSize"
  }

  private def blockParameters(
      format: ScalarFormat.UInt,
      maxBlockSize: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> format.canonicalName,
      "max-block-size" -> maxBlockSize.toString,
      "quantization-profile" ->
        BoundedLossyQuantizationContracts.RoundedBlockMinimumStep.id
    )

  private def codecParameters(
      format: ScalarFormat.UInt,
      maxBlockSize: Int,
      busBytes: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "bus-bytes" -> busBytes.toString,
      "format" -> format.canonicalName,
      "max-block-size" -> maxBlockSize.toString,
      "quantization-profile" ->
        BoundedLossyQuantizationContracts.RoundedBlockMinimumStep.id
    )

  private def blockConfig(maxBlockSize: Int): PayloadType.Record =
    PayloadType.Record(
      "modularhwcomp.record.szx-block-parse-config",
      Vector(
        RecordParameterBinding("frame-id-bits", "16"),
        RecordParameterBinding("max-block-size", maxBlockSize.toString)
      )
    )

  private def compressorConfig(maxBlockSize: Int): PayloadType.Record =
    PayloadType.Record(
      "modularhwcomp.record.szx-codec-config",
      Vector(
        RecordParameterBinding("contract-version-bits", "8"),
        RecordParameterBinding("count-bits", "64"),
        RecordParameterBinding("frame-id-bits", "16"),
        RecordParameterBinding("max-block-size", maxBlockSize.toString),
        RecordParameterBinding("quant-step-bits", "32")
      )
    )

  private def decompressorConfig(busBytes: Int): PayloadType.Record =
    PayloadType.Record(
      "modularhwcomp.record.frame-command",
      Vector(
        RecordParameterBinding("bus-bytes", busBytes.toString),
        RecordParameterBinding("contract-version-bits", "8"),
        RecordParameterBinding("count-bits", "64"),
        RecordParameterBinding("element-bits-field-bits", "7"),
        RecordParameterBinding("flags-bits", "8"),
        RecordParameterBinding("frame-id-bits", "16")
      )
    )

  private val streamStatus =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val frameResult = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1"))
  )

  /**
    * Exact ZXI1 serialization of one minimum-relative rounded-index block.
    *
    * Packing is internal to this format boundary, so the inverse parser emits
    * a packed record that must pass through the reusable fixed-width unpacker.
    */
  def offsetBlockSerializer(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val checked = requireProfile(format, maxBlockSize)
    val profile = BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
    ModuleContract(
      identity = offsetBlockSerializerIdentity,
      displayName = "ZXI1 rounded-offset block serializer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          BoundedLossyQuantizationContracts.codeBlock(
            checked, maxBlockSize, profile),
          blockData,
          "minimum-relative rounded-step indices with their block base and width"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          PayloadType.Bytes(
            1, Some(blockFormatIdentity(checked, maxBlockSize))),
          blockData,
          "one canonical ZXI1 constant or packed rounded-offset block record"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput =
        Some(7 + ((maxBlockSize * checked.storageBits + 7) / 8)),
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("szx"),
      elaborationParameters = blockParameters(checked, maxBlockSize)
    )
  }

  /** Strict ZXI1 block parser producing the reusable packed-code schema. */
  def blockParser(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val checked = requireProfile(format, maxBlockSize)
    val profile = BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
    ModuleContract(
      identity = blockParserIdentity,
      displayName = "ZXI1 rounded-offset block parser",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          blockConfig(maxBlockSize),
          configuration,
          "validated frame identity and runtime block size recovered from the ZXI1 header"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          PayloadType.Bytes(
            1, Some(blockFormatIdentity(checked, maxBlockSize))),
          blockData,
          "ordered canonical ZXI1 body bytes after header removal"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          ExactBlockBitPackingContracts.packedCodeBlock(
            checked,
            checked.storageBits,
            maxBlockSize,
            leadingZeroLane = false,
            profile.codeMeaning,
            profile.baseMeaning
          ),
          blockData,
          "validated LSB-first packed rounded-step indices and their block base"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          streamStatus,
          errorStatus,
          "one malformed-stream pulse for an invalid tag, length, base, width, padding, marker, or truncation"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("szx"),
      elaborationParameters = blockParameters(checked, maxBlockSize)
    )
  }

  /** Complete unsigned bounded ZXI1 compressor boundary. */
  def compressor(
      format: ScalarFormat,
      maxBlockSize: Int,
      outBytes: Int
  ): ModuleContract = {
    val checked = requireProfile(format, maxBlockSize, Some(outBytes))
    val encoded = frameFormatIdentity(checked, maxBlockSize)
    ModuleContract(
      identity = compressorIdentity,
      displayName = "Complete SZx/ZXI1 compressor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, compressorConfig(maxBlockSize),
          configuration,
          "known-count frame, runtime block size, and nonzero UInt32 quantization step"
        ),
        PortContract(
          "in", PortDirection.Input,
          PayloadType.Scalar(checked, 1, ScalarEnvelope.FramedSampleBeat),
          frameData,
          "one active unsigned sample per beat with canonical frame markers"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.Bytes(outBytes, Some(encoded)),
          frameData,
          "one self-describing canonical ZXI1 frame in contiguous low byte lanes"
        ),
        PortContract(
          "result", PortDirection.Output, frameResult, frameStatus,
          "one retained terminal result with exact byte and block counts"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound("floor(quantStep/2)"),
      maxOutputPerInput =
        Some(25 + 7 + ((maxBlockSize * checked.storageBits + 7) / 8)),
      inverse = Some(decompressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("szx"),
      elaborationParameters = codecParameters(
        checked, maxBlockSize, outBytes)
    )
  }

  /** Complete validating inverse of the bounded ZXI1 frame. */
  def decompressor(
      format: ScalarFormat,
      maxBlockSize: Int,
      inBytes: Int
  ): ModuleContract = {
    val checked = requireProfile(format, maxBlockSize, Some(inBytes))
    val encoded = frameFormatIdentity(checked, maxBlockSize)
    ModuleContract(
      identity = decompressorIdentity,
      displayName = "Complete SZx/ZXI1 decompressor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, decompressorConfig(inBytes),
          configuration,
          "current-version command whose type and optional counts must match the ZXI1 header"
        ),
        PortContract(
          "in", PortDirection.Input,
          PayloadType.Bytes(inBytes, Some(encoded)),
          frameData,
          "one complete self-describing canonical ZXI1 byte frame"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.Scalar(checked, 1, ScalarEnvelope.FramedSampleBeat),
          frameData,
          "minimum-plus-index-times-step representatives with unsigned saturation"
        ),
        PortContract(
          "result", PortDirection.Output, frameResult, frameStatus,
          "one retained terminal success or validation result"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound("floor(quantStep/2)"),
      maxOutputPerInput = Some(maxBlockSize),
      inverse = Some(compressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("szx"),
      elaborationParameters = codecParameters(
        checked, maxBlockSize, inBytes)
    )
  }
}
