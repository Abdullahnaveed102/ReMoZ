/*
 * ReMoZ | manifest | SmallDictionaryCodecContracts
 *
 * Strict native contracts for a bounded exact small-dictionary code pair.
 * - Methods: encoder, decoder, roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.coding.SmallDictionaryCodecParameters
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict native contracts for a bounded exact small-dictionary code pair. */
object SmallDictionaryCodecContracts {
  val encoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.small-dictionary-encoder")
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.small-dictionary-decoder")

  private val beatData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Beat,
    OrderingSemantics.InOrder)

  private def encodeRequest(
      parameters: SmallDictionaryCodecParameters
  ): PayloadType.NumericRecord = PayloadType.NumericRecord(
    s"modularhwcomp.record.small-dictionary-request-" +
      s"k${parameters.keyWidth}-e${parameters.maximumEntries}",
    Vector(
      NumericRecordField("key", ScalarFormat.UInt(parameters.keyWidth))) ++
      (0 until parameters.maximumEntries).map(index =>
        NumericRecordField(
          s"dictionary_$index",
          ScalarFormat.UInt(parameters.keyWidth))) ++
      Vector(
        NumericRecordField(
          "entry_count", ScalarFormat.UInt(parameters.countWidth)),
        NumericRecordField("is_valid", ScalarFormat.UInt(1))))

  private def encoded(
      parameters: SmallDictionaryCodecParameters
  ): PayloadType.NumericRecord = PayloadType.NumericRecord(
    s"modularhwcomp.record.small-dictionary-code-" +
      s"k${parameters.keyWidth}-e${parameters.maximumEntries}",
    Vector(
      NumericRecordField(
        "dictionary_index", ScalarFormat.UInt(parameters.indexWidth)),
      NumericRecordField("is_exception", ScalarFormat.UInt(1)),
      NumericRecordField(
        "exception_key", ScalarFormat.UInt(parameters.keyWidth))) ++
      (0 until parameters.maximumEntries).map(index =>
        NumericRecordField(
          s"dictionary_$index",
          ScalarFormat.UInt(parameters.keyWidth))) ++
      Vector(
        NumericRecordField(
          "entry_count", ScalarFormat.UInt(parameters.countWidth)),
        NumericRecordField("is_valid", ScalarFormat.UInt(1))))

  private def bindings(
      parameters: SmallDictionaryCodecParameters
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "key-width" -> parameters.keyWidth.toString,
      "maximum-entries" -> parameters.maximumEntries.toString)

  def encoder(
      parameters: SmallDictionaryCodecParameters
  ): ModuleContract = ModuleContract(
    identity = encoderIdentity,
    displayName = "Exact bounded small-dictionary encoder",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.BitstreamEntropy,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, encodeRequest(parameters), beatData,
        "one key and complete bounded dictionary; active entries are unique, " +
          "entry_count is one through maximum_entries, and unused slots are zero"),
      PortContract(
        "out", PortDirection.Output, encoded(parameters), beatData,
        "one exact dictionary code or explicit miss side value; a full " +
          "power-of-two dictionary may wrap its miss sentinel to zero because " +
          "is_exception remains authoritative")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(decoderIdentity),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = bindings(parameters))

  def decoder(
      parameters: SmallDictionaryCodecParameters
  ): ModuleContract = ModuleContract(
    identity = decoderIdentity,
    displayName = "Exact bounded small-dictionary decoder",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.BitstreamEntropy,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, encoded(parameters), beatData,
        "one canonical code or explicit miss record produced by the reciprocal " +
          "encoder, including the identical bounded dictionary"),
      PortContract(
        "out", PortDirection.Output, encodeRequest(parameters), beatData,
        "the exact original key and dictionary; malformed codes, duplicate " +
          "entries, nonzero unused slots, and noncanonical misses become invalid")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(encoderIdentity),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = bindings(parameters))
}

/** Direct reciprocal graph for the exact dictionary request/code records. */
object SmallDictionaryCodecInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.small-dictionary-code-round-trip")

  def roundTrip(
      parameters: SmallDictionaryCodecParameters
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val encoderContract = SmallDictionaryCodecContracts.encoder(parameters)
    val decoderContract = SmallDictionaryCodecContracts.decoder(parameters)
    val encoder = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("encoder", encoderContract),
      encoderContract)
    val decoder = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("decoder", decoderContract),
      decoderContract)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(encoder, decoder),
      Vector(ModuleInstanceEdge(
        encoder.identity, "out", decoder.identity, "in")))
  }
}
