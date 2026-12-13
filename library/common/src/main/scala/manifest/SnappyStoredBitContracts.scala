/*
 * ReMoZ | manifest | SnappyStoredBitContracts
 *
 * Native contracts for the exact scalar stored-bit Snappy composition.
 * - Methods: encodedFormatIdentity, compressor, decompressor.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the exact scalar stored-bit Snappy composition.
  *
  * The scalar-format binding is deliberately carried through both raw-byte and
  * SNI1 payload identities. Snappy itself remains byte-oriented, but this prevents
  * a graph from silently claiming that bytes serialized from one scalar
  * representation reconstruct a different representation of the same width.
  */
object SnappyStoredBitContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.snappy.simple-int-compressor"
  )
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.snappy.simple-int-decompressor"
  )
  val controllerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.control.stored-bit-byte-codec-round-trip-controller"
  )
  val sampleGuardIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.control.framed-sample-guard"
  )
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.snappy-stored-bit-round-trip"
  )

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val frameResult = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val framePulse = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameSidebandPulse = PortSemantics(
    PortRole.Sideband,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameSideband = PortSemantics(
    PortRole.Sideband,
    TransferProtocol.Combinational,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val resultPayload = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1"))
  )
  private val statusPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val completionPayload =
    PayloadType.Record("modularhwcomp.record.framed-sample-completion")
  private val abortPayload =
    PayloadType.Bits(1, BitOrder.LeastSignificantFirst)

  private def isPowerOfTwo(value: Int): Boolean =
    value > 0 && (value & (value - 1)) == 0

  private def requireFrameShape(
      maxFrameBytes: Int,
      tokenLiteralBytes: Int
  ): Unit = {
    require(maxFrameBytes >= 4 && isPowerOfTwo(maxFrameBytes),
      "Snappy maxFrameBytes must be a power of two of at least four")
    require(tokenLiteralBytes >= 1 && tokenLiteralBytes <= maxFrameBytes,
      "Snappy tokenLiteralBytes must be within the frame capacity")
  }

  private def formatBinding(sourceFormat: Option[ScalarFormat]): String =
    sourceFormat.map(_.canonicalName).getOrElse("unbound")

  private def commandPayload(
      countDomain: String,
      maxItems: Int,
      storageBits: Option[Int],
      signedData: Option[Boolean]
  ): PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.frame-command",
    Vector(
      RecordParameterBinding("count-domain", countDomain),
      RecordParameterBinding("max-items", maxItems.toString),
      RecordParameterBinding("signed-data", signedData.map(_.toString).getOrElse("runtime")),
      RecordParameterBinding("storage-bits", storageBits.map(_.toString).getOrElse("runtime"))
    )
  )

  private def guardCommandPayload(
      sourceFormat: ScalarFormat,
      lanes: Int
  ): PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.framed-sample-guard-command",
    Vector(
      RecordParameterBinding("lanes", lanes.toString),
      RecordParameterBinding("storage-bits", sourceFormat.storageBits.toString)
    )
  )
  private def rawFormatIdentity(sourceFormat: Option[ScalarFormat]): Option[String] =
    sourceFormat.map(ScalarFormatLittleEndian.byteFormatIdentity)

  /** Exact SNI1 byte grammar, qualified by the bound source representation. */
  def encodedFormatIdentity(sourceFormat: Option[ScalarFormat]): String =
    rawFormatIdentity(sourceFormat)
      .map(raw => s"$raw.snappy-sni1")
      .getOrElse("modularhwcomp.format.snappy-sni1")

  private def bytes(
      width: Int,
      formatIdentity: Option[String]
  ): PayloadType.Bytes = PayloadType.Bytes(width, formatIdentity)

  private def scalar(format: ScalarFormat, lanes: Int = 1): PayloadType.Scalar =
    PayloadType.Scalar(format, lanes, ScalarEnvelope.FramedSampleBeat)

  private def input(
      name: String,
      payload: PayloadType,
      semantics: PortSemantics,
      description: String
  ): PortContract =
    PortContract(name, PortDirection.Input, payload, semantics, description)

  private def output(
      name: String,
      payload: PayloadType,
      semantics: PortSemantics,
      description: String
  ): PortContract =
    PortContract(name, PortDirection.Output, payload, semantics, description)

  /** Native contract for the complete bounded SNI1 compressor top. */
  def compressor(
      maxFrameBytes: Int = 64,
      tokenLiteralBytes: Int = 8,
      tableEntries: Int = 256,
      outBytes: Int = 4,
      useBlockRamCandidateTable: Boolean = false,
      useBlockRamCandidateMetadata: Boolean = false,
      useRegisteredCompareBoundary: Boolean = false,
      useBlockRamSourceStorage: Boolean = false,
      useBlockRamContainerStorage: Boolean = false,
      useRegisteredCandidateHashAddress: Boolean = true,
      useCandidateResponseCaptureOverlap: Boolean = true,
      sourceFormat: Option[ScalarFormat] = None
  ): ModuleContract = {
    requireFrameShape(maxFrameBytes, tokenLiteralBytes)
    require(tableEntries >= 2 && isPowerOfTwo(tableEntries),
      "Snappy tableEntries must be a power of two of at least two")
    require(outBytes >= 1, "Snappy outBytes must be positive")
    sourceFormat.foreach(ScalarFormatLittleEndian.requireSupported)
    val cfgPayload = commandPayload(
      "byte",
      maxFrameBytes,
      sourceFormat.map(_.storageBits),
      Some(false)
    )

    ModuleContract(
      identity = compressorIdentity,
      displayName = "Complete bounded Snappy SNI1 compressor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        input("cfg", cfgPayload, frameConfiguration,
          "one independently accepted byte-domain frame command"),
        input("in", bytes(1, rawFormatIdentity(sourceFormat)), frameData,
          "one raw source byte in scalar little-endian order"),
        output("out", bytes(outBytes, Some(encodedFormatIdentity(sourceFormat))), frameData,
          "bounded SNI1 container bytes in contiguous low-order lanes"),
        output("result", resultPayload, frameResult,
          "terminal compressor result with one output-count lane")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(decompressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("snappy"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-frame-bytes" -> maxFrameBytes.toString,
        "out-bytes" -> outBytes.toString,
        "source-format" -> formatBinding(sourceFormat),
        "table-entries" -> tableEntries.toString,
        "token-literal-bytes" -> tokenLiteralBytes.toString,
        "use-block-ram-candidate-metadata" -> useBlockRamCandidateMetadata.toString,
        "use-block-ram-candidate-table" -> useBlockRamCandidateTable.toString,
        "use-block-ram-container-storage" -> useBlockRamContainerStorage.toString,
        "use-block-ram-source-storage" -> useBlockRamSourceStorage.toString,
        "use-candidate-response-capture-overlap" ->
          useCandidateResponseCaptureOverlap.toString,
        "use-registered-candidate-hash-address" ->
          useRegisteredCandidateHashAddress.toString,
        "use-registered-compare-boundary" -> useRegisteredCompareBoundary.toString
      )
    )
  }

  /** Native contract for the complete bounded SNI1 inverse top. */
  def decompressor(
      maxFrameBytes: Int = 64,
      tokenLiteralBytes: Int = 8,
      inBytes: Int = 4,
      useBlockRamHistory: Boolean = false,
      registerParserInput: Boolean = false,
      useDirectTokenParser: Boolean = false,
      useBlockRamContainerStorage: Boolean = false,
      useBlockRamFormatStorage: Boolean = false,
      sourceFormat: Option[ScalarFormat] = None
  ): ModuleContract = {
    requireFrameShape(maxFrameBytes, tokenLiteralBytes)
    require(inBytes >= 1, "Snappy inBytes must be positive")
    require(!useBlockRamFormatStorage || useDirectTokenParser,
      "Snappy block-RAM format storage requires the direct token parser")
    sourceFormat.foreach(ScalarFormatLittleEndian.requireSupported)
    val cfgPayload = commandPayload(
      "byte",
      maxFrameBytes,
      sourceFormat.map(_.storageBits),
      Some(false)
    )

    ModuleContract(
      identity = decompressorIdentity,
      displayName = "Complete bounded Snappy SNI1 decompressor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        input("cfg", cfgPayload, frameConfiguration,
          "one independently accepted compressed-byte frame command"),
        input("in", bytes(inBytes, Some(encodedFormatIdentity(sourceFormat))), frameData,
          "bounded SNI1 container bytes in contiguous low-order lanes"),
        output("out", bytes(1, rawFormatIdentity(sourceFormat)), frameData,
          "one exact reconstructed raw source byte"),
        output("result", resultPayload, frameResult,
          "terminal decompressor result with one output-count lane")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(compressorIdentity),
      reuseScope = ReuseScope.PipelineRecipe("snappy"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "in-bytes" -> inBytes.toString,
        "max-frame-bytes" -> maxFrameBytes.toString,
        "register-parser-input" -> registerParserInput.toString,
        "source-format" -> formatBinding(sourceFormat),
        "token-literal-bytes" -> tokenLiteralBytes.toString,
        "use-block-ram-container-storage" -> useBlockRamContainerStorage.toString,
        "use-block-ram-format-storage" -> useBlockRamFormatStorage.toString,
        "use-block-ram-history" -> useBlockRamHistory.toString,
        "use-direct-token-parser" -> useDirectTokenParser.toString
      )
    )
  }

  /**
    * Generic command/result arbiter for an exact scalar-to-byte-codec round trip.
    * Distinct child ports make command fan-out and result/error fan-in visible
    * as controller behavior instead of fictitious direct graph edges.
    */
  def controller(
      sourceFormat: ScalarFormat,
      maxFrameBytes: Int = 64,
      minimumEncodedBytes: Int = 25,
      expectedInverseBlockCount: Int = 1,
      inverseBlockCountMatchesCompressor: Boolean = true
  ): ModuleContract = {
    val storageBits = ScalarFormatLittleEndian.requireSupported(sourceFormat)
    val bytesPerScalar = storageBits / 8
    require(maxFrameBytes >= 4 && isPowerOfTwo(maxFrameBytes),
      "maxFrameBytes must be a power of two of at least four")
    require(maxFrameBytes % bytesPerScalar == 0,
      "maxFrameBytes must contain a whole number of source scalars")
    require(minimumEncodedBytes >= 1, "minimumEncodedBytes must be positive")
    require(expectedInverseBlockCount >= 0,
      "expectedInverseBlockCount cannot be negative")
    val scalarCfgPayload = commandPayload(
      "scalar",
      maxFrameBytes / bytesPerScalar,
      Some(storageBits),
      Some(ScalarFormat.signedData(sourceFormat))
    )
    val byteCfgPayload = commandPayload(
      "byte",
      maxFrameBytes,
      Some(storageBits),
      Some(false)
    )

    val guardCfgPayload = guardCommandPayload(sourceFormat, lanes = 1)
    ModuleContract(
      identity = controllerIdentity,
      displayName = "Stored-bit byte-codec round-trip lifecycle controller",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        input("cfg", scalarCfgPayload, frameConfiguration,
          "public command whose counts are expressed in source scalars"),
        output("compressor_cfg", byteCfgPayload, frameConfiguration,
          "byte-count command delivered independently to the compressor"),
        output("ingress_cfg", guardCfgPayload, frameConfiguration,
          "independently retained exact ingress-length command"),
        output("egress_cfg", guardCfgPayload, frameConfiguration,
          "independently retained exact egress-length command"),
        output("decompressor_cfg", byteCfgPayload, frameConfiguration,
          "unknown-input-count command delivered independently to the inverse"),
        input("compressor_result", resultPayload, frameResult,
          "terminal compressor result consumed exactly once"),
        input("decompressor_result", resultPayload, frameResult,
          "terminal inverse result consumed exactly once"),
        input("source_error", statusPayload, framePulse,
          "serializer protocol-error pulse"),
        input("ingress_error", statusPayload, framePulse,
          "public ingress guard protocol-error pulse"),
        input("parser_error", statusPayload, framePulse,
          "scalar parser protocol-error pulse"),
        input("sink_error", statusPayload, framePulse,
          "egress-guard protocol-error pulse"),
        input("sink_done", completionPayload, framePulse,
          "accepted scalar count after the final output transfer"),
        output("result", resultPayload, frameResult,
          "one composite result after both children and the scalar sink finish"),
        output("abort", abortPayload, frameSidebandPulse,
          "one-cycle child reset request after a terminal composite error"),
        output("ingress_clear", abortPayload, frameSideband,
          "clear ingress guard on abort or accepted composite result"),
        output("egress_clear", abortPayload, frameSideband,
          "clear egress guard on abort or accepted composite result"),
        output("public_data_enable", abortPayload, frameSideband,
          "high only in the supported, configured, error-free data window")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "expected-inverse-block-count" ->
          (if (inverseBlockCountMatchesCompressor) "compressor-record-count"
           else expectedInverseBlockCount.toString),
        "inverse-block-count-policy" ->
          (if (inverseBlockCountMatchesCompressor) "match-compressor" else "fixed"),
        "minimum-encoded-bytes" -> minimumEncodedBytes.toString,
        "max-frame-bytes" -> maxFrameBytes.toString,
        "source-format" -> sourceFormat.canonicalName
      )
    )
  }

  /** Native contract for the generic cfg-armed exact-length sample guard. */
  def sampleGuard(
      sourceFormat: ScalarFormat,
      lanes: Int = 1
  ): ModuleContract = {
    require(sourceFormat != null, "sourceFormat cannot be null")
    require(lanes >= 1, "sample-guard lanes must be positive")

    ModuleContract(
      identity = sampleGuardIdentity,
      displayName = "Configured framed sample guard",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        input("cfg", guardCommandPayload(sourceFormat, lanes), frameConfiguration,
          "independently accepted expected scalar count"),
        input("clear", abortPayload, frameSideband,
          "return to an unarmed clean boundary after result or abort"),
        input("in", scalar(sourceFormat, lanes), frameData,
          "framed scalar stream to validate, count, and forward"),
        output("out", scalar(sourceFormat, lanes), frameData,
          "unchanged legal framed scalar stream"),
        output("done", completionPayload, framePulse,
          "accepted scalar count emitted with the final downstream transfer"),
        output("error", statusPayload, framePulse,
          "wrong lane count, marker, exact length, or excess-sample status")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "lanes" -> lanes.toString,
        "source-format" -> sourceFormat.canonicalName
      )
    )
  }

  /** Native external contract for the complete scalar -> Snappy -> scalar top. */
  def roundTrip(
      sourceFormat: ScalarFormat,
      maxFrameBytes: Int = 64,
      tokenLiteralBytes: Int = 8,
      tableEntries: Int = 256,
      codecBytes: Int = 4,
      useProductionStorage: Boolean = false,
      insertCodecBridgeBuffer: Boolean = false
  ): ModuleContract = {
    val storageBits = ScalarFormatLittleEndian.requireSupported(sourceFormat)
    requireFrameShape(maxFrameBytes, tokenLiteralBytes)
    require(maxFrameBytes % (storageBits / 8) == 0,
      "Snappy maxFrameBytes must contain a whole number of source scalars")
    require(tableEntries >= 2 && isPowerOfTwo(tableEntries),
      "Snappy tableEntries must be a power of two of at least two")
    require(codecBytes >= 1, "Snappy codecBytes must be positive")
    val scalarCfgPayload = commandPayload(
      "scalar",
      maxFrameBytes / (storageBits / 8),
      Some(storageBits),
      Some(ScalarFormat.signedData(sourceFormat))
    )

    ModuleContract(
      identity = roundTripIdentity,
      displayName = "Exact scalar stored-bit Snappy round trip",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        input("cfg", scalarCfgPayload, frameConfiguration,
          "public frame command expressed in scalar items"),
        input("in", scalar(sourceFormat), frameData,
          "exact source scalar stored bits"),
        output("out", scalar(sourceFormat), frameData,
          "exact reconstructed source scalar stored bits"),
        output("result", resultPayload, frameResult,
          "composite completion after the final reconstructed scalar is accepted")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.PipelineRecipe("snappy"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "codec-bytes" -> codecBytes.toString,
        "insert-codec-bridge-buffer" -> insertCodecBridgeBuffer.toString,
        "max-frame-bytes" -> maxFrameBytes.toString,
        "source-format" -> sourceFormat.canonicalName,
        "table-entries" -> tableEntries.toString,
        "token-literal-bytes" -> tokenLiteralBytes.toString,
        "use-production-storage" -> useProductionStorage.toString
      )
    )
  }
}
