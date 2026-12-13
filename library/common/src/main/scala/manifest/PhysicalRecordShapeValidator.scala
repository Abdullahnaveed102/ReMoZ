/*
 * ReMoZ | manifest | PhysicalRecordShapeValidator
 *
 * Compare a record schema with the instantiated hardware.
 * - Check field order, nested tags, vector lengths, leaf types and widths.
 */

package modularhwcomp.manifest.registry

import chisel3._
import chisel3.experimental.DataMirror
import modularhwcomp.api.{ScalarFormat, ScalarFormatId}
import modularhwcomp.manifest.{DenseSideFrameStorageContracts, RawBlockArtifactStoreContracts, RawBlockBinary32NumericViewContracts, ZeroBitmapContracts}
import modularhwcomp.manifest.schema.{PayloadType, RecordParameterBinding}
import modularhwcomp.protocol.{BlockSample, DenseSideDenseBeat, OffsetBlock, PackedBlock, RawBlockArtifactReadResponse, SampleBlock, SparseMapBlock}

/**
  * Field-layout checks for the record schemas used by the published graphs.
  *
  * Templates describe types only: constructing them adds no IO or hardware.
  * The comparison includes declaration order, nested tag fields, vector length,
  * leaf kind and width. Equal flattened widths are therefore insufficient.
  * Numeric meaning and lifetime remain duties of the native contract checker;
  * a verified layout is not a proof of the values transferred at runtime.
  * Unknown schemas retain an explicit unavailable result for contributors.
  */
private[registry] object PhysicalRecordShapeValidator {
  import PhysicalPayloadShapeEvidence._

  /** Prevent a contributor registry from weakening an authoritative layout. */
  private[registry] def hasBuiltinRecord(payload: PayloadType): Boolean = payload match {
    case PayloadType.ScalarBlockRecord(schema, _, _, _) =>
      schema == ZeroBitmapContracts.sparseMapBlockSchema
    case PayloadType.NumericBlockRecord(schema, _, _, _) =>
      schema == "modularhwcomp.record.fixed-width-code-block" ||
        schema == "modularhwcomp.record.fixed-width-packed-code-block"
    case PayloadType.Record(schema, _) =>
      Set(RawBlockArtifactStoreContracts.readResponseSchema,
        DenseSideFrameStorageContracts.denseReadRequestSchema,
        DenseSideFrameStorageContracts.denseReadResponseSchema)(schema)
    case record: PayloadType.NumericRecord =>
      record.schemaIdentity.startsWith("modularhwcomp.record.raw-block-binary32-numeric-response-")
    case _ => false
  }

  private def parameters(values: Vector[RecordParameterBinding]): Map[String, String] =
    values.map(value => value.name -> value.value).toMap

  private def positive(values: Map[String, String], name: String): Int = {
    val text = values.getOrElse(name,
      throw new IllegalArgumentException(s"record lacks $name"))
    require(text.matches("[1-9][0-9]*"), s"record $name must be a positive integer")
    val number = BigInt(text)
    require(number.isValidInt, s"record $name exceeds the elaboration range")
    number.toInt
  }

  private val customBinaryFormat = "ieee-binary-e([1-9][0-9]*)-f([1-9][0-9]*)".r

  /**
    * Record factories carry full canonical representations, not just portable
    * catalog IDs. In particular, raw storage permits custom IEEE bit layouts.
    * Reconstruct their exact identity without widening the external query API
    * or implying arithmetic support. Factory equality below rejects aliases.
    * Opaque names are not expressible in the existing raw Record parameter
    * grammar; this checker does not silently broaden that separate contract.
    */
  private def canonicalFormat(value: String): ScalarFormat = value match {
    case "ieee-binary128" => ScalarFormat.binary128
    case customBinaryFormat(exponent, fraction) =>
      val exponentBits = positive(Map("bits" -> exponent), "bits")
      val fractionBits = positive(Map("bits" -> fraction), "bits")
      require(BigInt(exponentBits) + fractionBits + 1 <= Int.MaxValue,
        "custom IEEE storage width exceeds the elaboration range")
      ScalarFormat.IeeeBinary(exponentBits, fractionBits)
    case _ =>
      ScalarFormatId.parse(value.replace("ieee-binary", "ieee_binary")
        .replace("-q", "_q")).fold(
        reason => throw new IllegalArgumentException(reason), identity)
  }

  private def requirePayload(actual: PayloadType, canonical: PayloadType): Unit =
    require(actual == canonical, "record parameters or numeric fields differ from the named schema")

  /** Return None only for a schema whose field layout is not registered here. */
  private def template(payload: PayloadType): Option[(String, Data)] = payload match {
    case PayloadType.Block(format, capacity) =>
      Some("sample-block" -> new SampleBlock(capacity, format.storageBits))
    case PayloadType.BlockSample(format, _) =>
      Some("block-sample" -> new BlockSample(format.storageBits))
    case record @ PayloadType.ScalarBlockRecord(schema, format, capacity, _)
        if schema == ZeroBitmapContracts.sparseMapBlockSchema =>
      requirePayload(record, ZeroBitmapContracts.sparseMapBlock(format, capacity))
      Some("raw-or-zero-bitmap-block" -> new SparseMapBlock(capacity, format.storageBits))

    case PayloadType.NumericBlockRecord(schema, format, capacity, bindings)
        if schema == "modularhwcomp.record.fixed-width-code-block" ||
          schema == "modularhwcomp.record.fixed-width-packed-code-block" =>
      require(format.isInstanceOf[ScalarFormat.UInt], "fixed-width codes must declare UInt elements")
      val values = parameters(bindings)
      val packed = schema.endsWith("packed-code-block")
      val keys = Set("base-meaning", "code-meaning", "source-format") ++
        (if (packed) Set("bit-order", "leading-zero-lane") else Set.empty[String])
      require(values.keySet == keys, "fixed-width record parameter names differ from the schema")
      require(canonicalFormat(values("source-format")).isInstanceOf[ScalarFormat.IntegerFormat],
        "fixed-width source format must be integer")
      if (packed) {
        require(values("bit-order") == "lsb-first", "packed record must declare lsb-first order")
        require(Set("true", "false")(values("leading-zero-lane")),
          "packed record leading-zero-lane must be boolean")
        require(BigInt(capacity) * format.storageBits < Int.MaxValue,
          "packed record width exceeds the elaboration range")
        Some("fixed-width-packed-code-block" -> new PackedBlock(capacity, format.storageBits))
      } else Some("fixed-width-code-block" -> new OffsetBlock(capacity, format.storageBits))

    case record @ PayloadType.Record(schema, bindings)
        if schema == RawBlockArtifactStoreContracts.readResponseSchema =>
      val values = parameters(bindings)
      val capacity = positive(values, "max-block-size")
      val format = canonicalFormat(values.getOrElse("format", ""))
      requirePayload(record, RawBlockArtifactStoreContracts.readResponse(format, capacity))
      Some("raw-block-artifact-read-response" ->
        new RawBlockArtifactReadResponse(format.storageBits, capacity))

    case record: PayloadType.NumericRecord
        if record.schemaIdentity.startsWith(
          "modularhwcomp.record.raw-block-binary32-numeric-response-") =>
      val suffix = record.schemaIdentity.stripPrefix(
        "modularhwcomp.record.raw-block-binary32-numeric-response-")
      val capacity = positive(Map("capacity" -> suffix), "capacity")
      requirePayload(record, RawBlockBinary32NumericViewContracts.numericResponse(capacity))
      Some("raw-block-binary32-numeric-response" ->
        new RawBlockArtifactReadResponse(32, capacity))

    case record @ PayloadType.Record(schema, bindings)
        if schema == DenseSideFrameStorageContracts.denseReadRequestSchema =>
      val capacity = positive(parameters(bindings), "capacity")
      requirePayload(record, DenseSideFrameStorageContracts.denseReadRequest(capacity))
      Some("dense-side-dense-read-request" ->
        UInt(math.max(1, chisel3.util.log2Ceil(capacity)).W))
    case record @ PayloadType.Record(schema, bindings)
        if schema == DenseSideFrameStorageContracts.denseReadResponseSchema =>
      val values = parameters(bindings)
      val capacity = positive(values, "capacity")
      val bits = positive(values, "dense-bits")
      requirePayload(record, DenseSideFrameStorageContracts.denseReadResponse(bits, capacity))
      Some("dense-side-dense-read-response" -> new DenseSideDenseBeat(bits))
    case _ => None
  }

  /** Compare full layouts rather than accepting two identically wrong widths. */
  private def compare(data: Data, expected: Data, path: String): Either[String, Unit] = {
    def wrong(detail: String): Left[String, Unit] = Left(s"$path: $detail")
    (data, expected) match {
      case (observed: Record, wanted: Record) =>
        val actualFields = observed.elements.keys.toVector
        val wantedFields = wanted.elements.keys.toVector
        if (actualFields != wantedFields)
          wrong(s"ordered fields $actualFields != $wantedFields")
        else wantedFields.foldLeft[Either[String, Unit]](Right(())) { (result, field) =>
          result.flatMap(_ => compare(observed.elements(field), wanted.elements(field), s"$path.$field"))
        }
      case (observed: Vec[_], wanted: Vec[_]) =>
        if (observed.length != wanted.length)
          wrong(s"vector length ${observed.length} != ${wanted.length}")
        else (0 until wanted.length).foldLeft[Either[String, Unit]](Right(())) { (result, lane) =>
          result.flatMap(_ => compare(observed(lane), wanted(lane), s"$path[$lane]"))
        }
      case (_: Bool, _: Bool) => Right(())
      case (_: Bool, _) | (_, _: Bool) => wrong("Bool/UInt leaf kind mismatch")
      case (observed: UInt, wanted: UInt) =>
        if (observed.getWidth == wanted.getWidth) Right(())
        else wrong(s"UInt width ${observed.getWidth} != ${wanted.getWidth}")
      case (observed: SInt, wanted: SInt) =>
        if (observed.getWidth == wanted.getWidth) Right(())
        else wrong(s"SInt width ${observed.getWidth} != ${wanted.getWidth}")
      case _ => wrong(s"leaf/aggregate kind ${data.getClass.getSimpleName} != ${expected.getClass.getSimpleName}")
    }
  }

  def validate(
      data: Data,
      payload: PayloadType,
      recordLayouts: PhysicalRecordLayoutRegistry = PhysicalRecordLayoutRegistry.empty
  ): Either[String, PhysicalPayloadShapeEvidence] = {
    try {
      template(payload) match {
        case Some((name, expected)) =>
          val direction = DataMirror.directionOf(data)
          if (direction != ActualDirection.Input && direction != ActualDirection.Output &&
              direction != ActualDirection.Unspecified)
            Left(s"$name has mixed physical payload directions")
          else compare(data, expected, "payload").map(_ =>
            Verified(s"$name(ordered-fields,nested-tags,vectors,leaf-kinds-and-widths)"))
        case None => recordLayouts.get(payload) match {
          case Some(layout) =>
            val direction = DataMirror.directionOf(data)
            if (direction != ActualDirection.Input && direction != ActualDirection.Output &&
                direction != ActualDirection.Unspecified)
              Left("contributor record has mixed physical payload directions")
            else layout.compare(data, "payload").map(_ => Verified(
              s"contributor-record(complete-payload=$payload,layout=$layout)"))
          case None => Right(SchemaUnavailable(
            s"no registered RTL shape validator for ${payload.getClass.getSimpleName}; " +
              s"observed ${data.getClass.getSimpleName}(width=${data.getWidth})"))
        }
      }
    } catch {
      case error: IllegalArgumentException => Left(error.getMessage)
    }
  }
}
