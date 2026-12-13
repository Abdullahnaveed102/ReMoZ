/*
 * ReMoZ | manifest | PredictiveEscapeNativeContracts
 *
 * Strict complete-codec contracts for the production PEH1 pipeline.
 * - Methods: formatIdentity, compressor, decompressor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Strict complete-codec contracts for the production PEH1 pipeline.
  *
  * PEH1 maps a bounded predictive residual into a seven-bit dense code plus
  * optional source-width side data, then selects exact raw, fixed-width, or
  * Huffman storage. The selection and byte grammar remain codec-specific;
  * their underlying storage, histogram, tree, prefix, and byte adapters retain
  * their separately published generic contracts.
  */
object PredictiveEscapeNativeContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.predictive-escape-huffman.compressor-addressed"
  )
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.predictive-escape-huffman.decompressor-addressed"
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

  private def requireProfile(
      format: ScalarFormat,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      busBytes: Int
  ): ScalarFormat = {
    require(format != null, "PEH scalar format cannot be null")
    format match {
      case value: ScalarFormat.UInt =>
        require(Set(8, 16, 32).contains(value.bits),
          "PEH supports UInt8, UInt16, or UInt32")
      case value: ScalarFormat.SInt =>
        require(Set(8, 16, 32).contains(value.bits),
          "PEH supports SInt8, SInt16, or SInt32")
      case _ =>
        throw new IllegalArgumentException(
          s"PEH requires an integer scalar format, not ${format.canonicalName}")
    }
    require(maxFrameSamples >= 2 && maxFrameSamples <= 4096,
      "PEH maximum frame size must be in [2, 4096]")
    require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSamples,
      "PEH code-entry capacity must be in [2, maxFrameSamples]")
    require(maxCodeEntries <= 128,
      "PEH seven-bit dense symbols support at most 128 code entries")
    require(
      maxCodeBits >= math.max(1, maxCodeEntries - 1) && maxCodeBits <= 127,
      "PEH compressor code depth must cover the worst-case tree and fit seven bits"
    )
    require(busBytes >= 1, "PEH byte-bus width must be positive")
    format
  }

  def formatIdentity(
      format: ScalarFormat,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): String = {
    val checked = requireProfile(
      format, maxFrameSamples, maxCodeEntries, maxCodeBits, 1)
    s"modularhwcomp.format.peh1.${checked.canonicalName}" +
      s".frame-$maxFrameSamples.codes-$maxCodeEntries.depth-$maxCodeBits"
  }

  private def parameters(
      format: ScalarFormat,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      busBytes: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "bus-bytes" -> busBytes.toString,
      "dense-code-bits" -> "7",
      "format" -> format.canonicalName,
      "max-code-bits" -> maxCodeBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-samples" -> maxFrameSamples.toString,
      "selection-modes" -> "raw-fixed7-huffman7"
    )

  private def compressorConfig(
      format: ScalarFormat,
      maxFrameSamples: Int
  ): PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.peh1-codec-config",
    Vector(
      RecordParameterBinding("count-bits", "64"),
      RecordParameterBinding("error-bound-bits", format.storageBits.toString),
      RecordParameterBinding("frame-id-bits", "16"),
      RecordParameterBinding("max-frame-samples", maxFrameSamples.toString),
      RecordParameterBinding("restart-interval-bits", "32")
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

  private val frameResult = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1"))
  )

  /** Complete production addressed PEH1 compressor boundary. */
  def compressor(
      format: ScalarFormat,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      outBytes: Int
  ): ModuleContract = {
    val checked = requireProfile(
      format, maxFrameSamples, maxCodeEntries, maxCodeBits, outBytes)
    val encoded = formatIdentity(
      checked, maxFrameSamples, maxCodeEntries, maxCodeBits)
    val rawBytes = maxFrameSamples * (checked.storageBits / 8)
    val fixedBytes = ((maxFrameSamples * 7 + 7) / 8) + rawBytes
    val huffmanBytes = 3 * maxCodeEntries - 1 +
      ((maxFrameSamples * maxCodeBits + 7) / 8) + rawBytes
    ModuleContract(
      identity = compressorIdentity,
      displayName = "Complete addressed PEH1 compressor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          compressorConfig(checked, maxFrameSamples),
          configuration,
          "known-count frame, positive error bound, and positive restart interval"
        ),
        PortContract(
          "in", PortDirection.Input,
          PayloadType.Scalar(checked, 1, ScalarEnvelope.FramedSampleBeat),
          frameData,
          "one active integer sample per beat with canonical frame markers"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.Bytes(outBytes, Some(encoded)),
          frameData,
          "one canonical PEH1 raw, fixed7, or Huffman7 file"
        ),
        PortContract(
          "result", PortDirection.Output, frameResult, frameStatus,
          "one retained terminal result with the selected byte count"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound("runtime E"),
      maxOutputPerInput = Some(40 + Seq(rawBytes, fixedBytes, huffmanBytes).max),
      inverse = Some(decompressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("predictiveescapehuffman"),
      elaborationParameters = parameters(
        checked, maxFrameSamples, maxCodeEntries, maxCodeBits, outBytes)
    )
  }

  /** Complete strict addressed inverse of the selected PEH1 file. */
  def decompressor(
      format: ScalarFormat,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      inBytes: Int
  ): ModuleContract = {
    val checked = requireProfile(
      format, maxFrameSamples, maxCodeEntries, maxCodeBits, inBytes)
    val encoded = formatIdentity(
      checked, maxFrameSamples, maxCodeEntries, maxCodeBits)
    ModuleContract(
      identity = decompressorIdentity,
      displayName = "Complete addressed PEH1 decompressor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, decompressorConfig(inBytes),
          configuration,
          "current-version command whose type and counts must match the PEH1 header"
        ),
        PortContract(
          "in", PortDirection.Input,
          PayloadType.Bytes(inBytes, Some(encoded)),
          frameData,
          "one complete canonical PEH1 byte frame"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.Scalar(checked, 1, ScalarEnvelope.FramedSampleBeat),
          frameData,
          "bounded reconstructed samples with exact bypassed raw patterns"
        ),
        PortContract(
          "result", PortDirection.Output, frameResult, frameStatus,
          "one retained terminal success or validation result"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound("runtime E"),
      maxOutputPerInput = Some(maxFrameSamples),
      inverse = Some(compressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("predictiveescapehuffman"),
      elaborationParameters = parameters(
        checked, maxFrameSamples, maxCodeEntries, maxCodeBits, inBytes)
    )
  }
}
