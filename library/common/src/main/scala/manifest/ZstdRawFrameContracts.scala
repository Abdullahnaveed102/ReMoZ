/*
 * ReMoZ | manifest | ZstdRawFrameContracts
 *
 * Strict reciprocal contracts for the bounded RFC 8878 raw-frame subset.
 * - Methods: encoder, decoder.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/** Strict reciprocal contracts for the bounded RFC 8878 raw-frame subset. */
object ZstdRawFrameContracts {
  val encoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.zstd.raw-single-segment-encoder")
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.zstd.raw-single-segment-decoder")
  val formatIdentity: String =
    "modularhwcomp.format.zstd-rfc8878-single-segment-one-raw-block"

  private val configuration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private def checked(maxBytes: Int): Unit =
    require(maxBytes >= 1 && maxBytes <= 131072,
      "one raw Zstandard block is limited to 128 KiB")

  private def configPayload(maxBytes: Int, decode: Boolean) =
    PayloadType.Record(
      if (decode)
        "modularhwcomp.record.zstd-raw-frame-decode-config"
      else
        "modularhwcomp.record.zstd-raw-frame-config",
      Vector(
        RecordParameterBinding("frame-id-bits", "16"),
        RecordParameterBinding("max-bytes", maxBytes.toString)
      )
    )
  private def descriptorPayload(maxBytes: Int) = PayloadType.Record(
    "modularhwcomp.record.zstd-raw-frame-descriptor",
    Vector(
      RecordParameterBinding("frame-id-bits", "16"),
      RecordParameterBinding("max-bytes", maxBytes.toString)
    )
  )
  private def rawBytes(rawFormatIdentity: Option[String]) =
    PayloadType.Bytes(1, rawFormatIdentity)
  private val zstdBytes = PayloadType.Bytes(1, Some(formatIdentity))
  private val streamStatus =
    PayloadType.Record("modularhwcomp.record.stream-status")

  def encoder(
      maxBytes: Int = 8192,
      rawFormatIdentity: Option[String] = None
  ): ModuleContract = {
    checked(maxBytes)
    ModuleContract(
      identity = encoderIdentity,
      displayName = "RFC 8878 single-segment raw-frame encoder",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input, configPayload(maxBytes, false),
          configuration,
          "one frame identity and exact nonzero byte count no greater than max-bytes"),
        PortContract("in", PortDirection.Input, rawBytes(rawFormatIdentity), frameData,
          "exactly cfg.byteCount canonical one-byte beats with exact frame markers"),
        PortContract("descriptor", PortDirection.Output,
          descriptorPayload(maxBytes), frameMetadata,
          "one stable descriptor before any frame byte; output size is input plus 16"),
        PortContract("out", PortDirection.Output, zstdBytes, frameData,
          "one legal RFC 8878 frame with magic, eight-byte FCS, no dictionary or checksum, and one final raw block"),
        PortContract("error", PortDirection.Output, streamStatus, frameError,
          "one-shot UnsupportedConfig or ProtocolViolation; malformed input is drained to its declared boundary")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(decoderIdentity),
      reuseScope = ReuseScope.FormatBoundary("zstd"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "block-count" -> "1",
        "block-type" -> "raw",
        "checksum" -> "false",
        "dictionary" -> "false",
        "max-bytes" -> maxBytes.toString,
        "raw-format" -> rawFormatIdentity.getOrElse("unformatted"),
        "single-segment" -> "true"
      )
    )
  }

  def decoder(
      maxBytes: Int = 8192,
      rawFormatIdentity: Option[String] = None
  ): ModuleContract = {
    checked(maxBytes)
    ModuleContract(
      identity = decoderIdentity,
      displayName = "Validating RFC 8878 single-segment raw-frame decoder",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input, configPayload(maxBytes, true),
          configuration,
          "one frame identity, expected decoded byte count, and exact encoded count equal to decoded count plus 16"),
        PortContract("in", PortDirection.Input, zstdBytes, frameData,
          "one complete frame in the exact bounded raw Zstandard profile"),
        PortContract("descriptor", PortDirection.Output,
          descriptorPayload(maxBytes), frameMetadata,
          "one stable descriptor after the complete 16-byte header validates and before payload release"),
        PortContract("out", PortDirection.Output, rawBytes(rawFormatIdentity), frameData,
          "the original byte stream, retagged with exact payload frame markers"),
        PortContract("error", PortDirection.Output, streamStatus, frameError,
          "one-shot UnsupportedConfig or MalformedStream; unsupported Zstandard features are never silently accepted")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(encoderIdentity),
      reuseScope = ReuseScope.FormatBoundary("zstd"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "block-count" -> "1",
        "block-type" -> "raw",
        "checksum" -> "false",
        "dictionary" -> "false",
        "max-bytes" -> maxBytes.toString,
        "raw-format" -> rawFormatIdentity.getOrElse("unformatted"),
        "single-segment" -> "true"
      )
    )
  }
}
