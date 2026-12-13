/*
 * ReMoZ | manifest | SparseMapNativeContracts
 *
 * Define the SPM1 block and frame formats.
 * - Pair the block serializer with its parser.
 * - Bind the complete encoder and decoder to the same frame format.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native typed contracts for the exact `SPM1` block format and complete codec.
  *
  * The generic scheduler/collector, zero-bitmap transform, byte-width adapters,
  * and inverse expander retain their own stable contracts. This object covers
  * only the SPM-specific byte grammar and complete integration boundary; it
  * therefore does not promote codec control into the generic module library.
  */
object SparseMapNativeContracts {
  val blockSerializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.sparse-map.block-serializer"
  )
  val blockParserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.sparse-map.block-parser"
  )
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.sparse-map.compressor"
  )
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.sparse-map.decompressor"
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
  ): ScalarFormat = {
    require(format != null, "SPM scalar format cannot be null")
    require(
      format.isInstanceOf[ScalarFormat.IntegerFormat],
      "the published SPM1 profile accepts signed or unsigned integers only"
    )
    require(
      Set(8, 16, 32).contains(format.storageBits),
      "the published SPM1 profile supports 8-, 16-, or 32-bit integers"
    )
    require(
      maxBlockSize >= 1 && maxBlockSize <= 255,
      "SPM1 maximum block size must be between 1 and 255"
    )
    busBytes.foreach(width => require(width >= 1, "SPM1 byte-bus width must be positive"))
    format
  }

  /** Exact complete-frame format identity; profile changes cannot wire silently. */
  def frameFormatIdentity(
      format: ScalarFormat,
      maxBlockSize: Int
  ): String = {
    val checked = requireProfile(format, maxBlockSize)
    s"modularhwcomp.format.spm1.${checked.canonicalName}.block-$maxBlockSize"
  }

  /** Exact block-body format identity used only below the SPM frame controller. */
  def blockFormatIdentity(
      format: ScalarFormat,
      maxBlockSize: Int
  ): String = {
    val checked = requireProfile(format, maxBlockSize)
    s"modularhwcomp.format.spm1-block.${checked.canonicalName}.block-$maxBlockSize"
  }

  private def blockParameters(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> format.canonicalName,
      "max-block-size" -> maxBlockSize.toString
    )

  private def codecParameters(
      format: ScalarFormat,
      maxBlockSize: Int,
      busBytes: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "bus-bytes" -> busBytes.toString,
      "format" -> format.canonicalName,
      "max-block-size" -> maxBlockSize.toString
    )

  private def blockConfig(maxBlockSize: Int): PayloadType.Record =
    PayloadType.Record(
      "modularhwcomp.record.spm-block-parse-config",
      Vector(
        RecordParameterBinding("frame-id-bits", "16"),
        RecordParameterBinding("max-block-size", maxBlockSize.toString)
      )
    )

  private def compressorConfig(maxBlockSize: Int): PayloadType.Record =
    PayloadType.Record(
      "modularhwcomp.record.spm-codec-config",
      Vector(
        RecordParameterBinding("contract-version-bits", "8"),
        RecordParameterBinding("count-bits", "64"),
        RecordParameterBinding("frame-id-bits", "16"),
        RecordParameterBinding("max-block-size", maxBlockSize.toString)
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

  /** Tag/length/bitmap-or-raw serialization of one canonical SPM block. */
  def blockSerializer(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val checked = requireProfile(format, maxBlockSize)
    ModuleContract(
      identity = blockSerializerIdentity,
      displayName = "SPM1 block serializer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          ZeroBitmapContracts.sparseMapBlock(checked, maxBlockSize),
          blockData,
          "one canonical raw-or-zero-bitmap block selected by the reusable splitter"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          PayloadType.Bytes(1, Some(blockFormatIdentity(checked, maxBlockSize))),
          blockData,
          "SPM1 tag, item count, and raw or bitmap-plus-values bytes; the last block marks frame end"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(2 + maxBlockSize * (checked.storageBits / 8)),
      inverse = Some(blockParserIdentity),
      reuseScope = ReuseScope.FormatBoundary("sparsemap"),
      elaborationParameters = blockParameters(checked, maxBlockSize)
    )
  }

  /** Strict configured inverse of [[blockSerializer]]. */
  def blockParser(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val checked = requireProfile(format, maxBlockSize)
    ModuleContract(
      identity = blockParserIdentity,
      displayName = "SPM1 block parser",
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
          "validated frame identity and runtime block size recovered from the SPM1 header"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          PayloadType.Bytes(1, Some(blockFormatIdentity(checked, maxBlockSize))),
          blockData,
          "ordered SPM1 body bytes after header removal"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          ZeroBitmapContracts.sparseMapBlock(checked, maxBlockSize),
          blockData,
          "validated raw-or-zero-bitmap record with exact active stored patterns"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          streamStatus,
          errorStatus,
          "one malformed-stream pulse for an invalid tag, length, bitmap, marker, or truncation"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(blockSerializerIdentity),
      reuseScope = ReuseScope.FormatBoundary("sparsemap"),
      elaborationParameters = blockParameters(checked, maxBlockSize)
    )
  }

  /** Complete lossless SPM1 frame compressor boundary. */
  def compressor(
      format: ScalarFormat,
      maxBlockSize: Int,
      outBytes: Int
  ): ModuleContract = {
    val checked = requireProfile(format, maxBlockSize, Some(outBytes))
    val encoded = frameFormatIdentity(checked, maxBlockSize)
    ModuleContract(
      identity = compressorIdentity,
      displayName = "Complete SPM1 compressor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          compressorConfig(maxBlockSize),
          configuration,
          "one bounded SPM frame configuration with known matching input and source counts"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          PayloadType.Scalar(checked, 1, ScalarEnvelope.FramedSampleBeat),
          frameData,
          "one active integer stored pattern per beat with canonical frame markers"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          PayloadType.Bytes(outBytes, Some(encoded)),
          frameData,
          "one exact self-describing SPM1 frame in contiguous low byte lanes"
        ),
        PortContract(
          "result",
          PortDirection.Output,
          frameResult,
          frameStatus,
          "one retained terminal result with byte and block counts"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(2 + maxBlockSize * (checked.storageBits / 8)),
      inverse = Some(decompressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("sparsemap"),
      elaborationParameters = codecParameters(checked, maxBlockSize, outBytes)
    )
  }

  /** Complete validating lossless SPM1 frame inverse boundary. */
  def decompressor(
      format: ScalarFormat,
      maxBlockSize: Int,
      inBytes: Int
  ): ModuleContract = {
    val checked = requireProfile(format, maxBlockSize, Some(inBytes))
    val encoded = frameFormatIdentity(checked, maxBlockSize)
    ModuleContract(
      identity = decompressorIdentity,
      displayName = "Complete SPM1 decompressor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          decompressorConfig(inBytes),
          configuration,
          "one current-version command whose type and optional counts must match the SPM1 header"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          PayloadType.Bytes(inBytes, Some(encoded)),
          frameData,
          "one complete self-describing SPM1 byte frame"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          PayloadType.Scalar(checked, 1, ScalarEnvelope.FramedSampleBeat),
          frameData,
          "the exact source integer patterns with reconstructed frame markers"
        ),
        PortContract(
          "result",
          PortDirection.Output,
          frameResult,
          frameStatus,
          "one retained terminal success or validation result"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxBlockSize),
      inverse = Some(compressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("sparsemap"),
      elaborationParameters = codecParameters(checked, maxBlockSize, inBytes)
    )
  }
}
