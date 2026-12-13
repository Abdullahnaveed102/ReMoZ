/*
 * ReMoZ | manifest | ZstdCompressedBackendContracts
 *
 * Contract-first boundary for a real compressed RFC 8878 Zstandard backend.
 * - Methods: encoderForRawFormat, decoderForRawFormat.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Contract-first boundary for a real compressed RFC 8878 Zstandard backend.
  *
  * The selected forward implementation is the pinned AMD Vitis Libraries
  * zstdCompressCore. It performs LZ77, Huffman, FSE, block selection, and frame
  * packing. The reciprocal backend is AMD zstdDecompressStream. These contracts
  * promise standards interoperability, not byte or ratio identity with a
  * particular libzstd compression level.
  *
  * Physical wrappers hide the encoder's 9-bit input/35-bit output records and
  * the decoder's paired 32-bit/4-bit input plus 72-bit output records behind
  * canonical scalar ByteBeat boundaries. Codec compositions therefore remain
  * independent of external-IP stream widths and terminal conventions.
  */
object ZstdCompressedBackendContracts {
  val encoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.zstd.compressed-frame-encoder")
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.zstd.compressed-frame-decoder")
  val formatIdentity: String =
    "modularhwcomp.format.zstd-rfc8878-compressed-32k"

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val status = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val rawBytes = PayloadType.Bytes(1)
  private val zstdBytes = PayloadType.Bytes(1, Some(formatIdentity))
  private val streamStatus =
    PayloadType.Record("modularhwcomp.record.stream-status")

  private val commonParameters: Seq[(String, String)] = Seq(
    "block-bytes" -> "32768",
    "canonical-byte-lanes" -> "1",
    "checksum" -> "false",
    "dictionary" -> "false",
    "source-commit" -> "1204c74cf86ff1e54e0933849328cb9ef7ae7fa6",
    "source-tag" -> "v2022-1-update3",
    "target-part" -> "xcv80-lsva4737-2mhp-e-s",
    "window-bytes" -> "32768"
  )

  private val encoderParameters =
    ElaborationParameterBinding.canonical(
      (commonParameters ++ Seq(
        "backend" -> "amd-vitis-zstd-compress-core",
        "physical-input" -> "data8-plus-strobe1",
        "physical-output" -> "data32-plus-count3",
        "qualified-fmax-mhz" -> "304.97",
        "qualified-route-repeats" -> "2",
        "schedule-overlay" -> "fse-header-ii2:fse-sequence-ii2"
      )): _*
    )

  private val decoderParameters =
    ElaborationParameterBinding.canonical(
      (commonParameters ++ Seq(
        "backend" -> "amd-vitis-zstd-decompress-stream",
        "physical-input" -> "data32-plus-count4",
        "physical-output" -> "data64-plus-mask8",
        "qualified-fmax-mhz" -> "303.40",
        "qualified-route-repeats" -> "2",
        "schedule-overlay" -> (
          "sequence-bits-ii3:sequence-codes-ii2:huffman-weights-ii2:" +
            "huffman-bits-ii2:literal-align-ii2:lz-replay-ii2")
      )): _*
    )

  val encoder: ModuleContract = ModuleContract(
    identity = encoderIdentity,
    displayName = "Compressed RFC 8878 Zstandard backend encoder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, rawBytes, frameData,
        "one nonempty canonical scalar-byte frame; first is asserted only on " +
          "the first byte, last only on the final byte, and inactive bits are zero"
      ),
      PortContract(
        "out", PortDirection.Output, zstdBytes, frameData,
        "one independently decodable RFC 8878 frame serialized as canonical " +
          "scalar-byte beats with exact whole-frame markers"
      ),
      PortContract(
        "error", PortDirection.Output, streamStatus, status,
        "one-shot ProtocolViolation or physical-adapter InternalError; an " +
          "active malformed transaction is reset and never completes successfully"
      )
    ),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(decoderIdentity),
    reuseScope = ReuseScope.FormatBoundary("zstd"),
    elaborationParameters = encoderParameters
  )

  val decoder: ModuleContract = ModuleContract(
    identity = decoderIdentity,
    displayName = "Reciprocal compressed RFC 8878 Zstandard backend decoder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, zstdBytes, frameData,
        "one complete frame emitted by the reciprocal encoder, serialized as " +
          "canonical scalar-byte beats with exact whole-frame markers"
      ),
      PortContract(
        "out", PortDirection.Output, rawBytes, frameData,
        "the exact original scalar-byte frame with canonical first and last markers"
      ),
      PortContract(
        "error", PortDirection.Output, streamStatus, status,
        "canonical ProtocolViolation or physical-adapter InternalError; the " +
          "selected backend exposes no arbitrary-corrupt-bitstream status port"
      )
    ),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(encoderIdentity),
    reuseScope = ReuseScope.FormatBoundary("zstd"),
    elaborationParameters = decoderParameters
  )

  /**
    * Binds the otherwise opaque raw-byte input to an upstream byte grammar.
    *
    * Zstandard does not interpret the uncompressed payload, so this changes
    * only composition-time semantics; the selected hardware is identical.
    */
  def encoderForRawFormat(rawFormatIdentity: String): ModuleContract = {
    require(rawFormatIdentity != null && rawFormatIdentity.nonEmpty)
    encoder.copy(ports = encoder.ports.map {
      case port if port.name == "in" =>
        port.copy(payload = PayloadType.Bytes(1, Some(rawFormatIdentity)))
      case port => port
    })
  }

  /** Exact reciprocal binding for the decompressed raw-byte output. */
  def decoderForRawFormat(rawFormatIdentity: String): ModuleContract = {
    require(rawFormatIdentity != null && rawFormatIdentity.nonEmpty)
    decoder.copy(ports = decoder.ports.map {
      case port if port.name == "out" =>
        port.copy(payload = PayloadType.Bytes(1, Some(rawFormatIdentity)))
      case port => port
    })
  }
}
