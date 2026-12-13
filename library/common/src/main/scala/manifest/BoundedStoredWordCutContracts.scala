/*
 * ReMoZ | manifest | BoundedStoredWordCutContracts
 *
 * Strict native contracts for a runtime-bounded exact stored-word cut pair.
 * - Methods: splitter, joiner, roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.BoundedStoredWordCutParameters
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Strict native contracts for a runtime-bounded exact stored-word cut pair.
  *
  * These contracts preserve representation bits; they deliberately attach no
  * floating arithmetic, ordering, rounding, or canonicalization semantics.
  */
object BoundedStoredWordCutContracts {
  val splitterIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.bounded-stored-word-cut-splitter")
  val joinerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.bounded-stored-word-cut-joiner")

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder)

  private def check(
      format: ScalarFormat,
      parameters: BoundedStoredWordCutParameters
  ): Unit = {
    require(format != null, "stored-word source format cannot be null")
    require(
      format.storageBits == parameters.wordWidth,
      s"source format width ${format.storageBits} does not match stored-word " +
        s"width ${parameters.wordWidth}")
  }

  private def word(
      format: ScalarFormat,
      parameters: BoundedStoredWordCutParameters
  ): PayloadType.NumericRecord = PayloadType.NumericRecord(
    s"modularhwcomp.record.stored-word-cut-word-" +
      s"w${parameters.wordWidth}-r${parameters.minimumRightWidth}-" +
      s"${parameters.maximumRightWidth}-${format.canonicalName}",
    Vector(
      NumericRecordField("stored_bits", format),
      NumericRecordField(
        "right_width", ScalarFormat.UInt(parameters.rightWidthBits)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1))))

  private def parts(
      format: ScalarFormat,
      parameters: BoundedStoredWordCutParameters
  ): PayloadType.NumericRecord = PayloadType.NumericRecord(
    s"modularhwcomp.record.stored-word-cut-parts-" +
      s"w${parameters.wordWidth}-r${parameters.minimumRightWidth}-" +
      s"${parameters.maximumRightWidth}-${format.canonicalName}",
    Vector(
      NumericRecordField(
        "left_bits", ScalarFormat.UInt(parameters.maximumLeftWidth)),
      NumericRecordField(
        "right_bits",
        ScalarFormat.UInt(parameters.maximumStoredRightWidth)),
      NumericRecordField(
        "right_width", ScalarFormat.UInt(parameters.rightWidthBits)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1))))

  private def bindings(
      format: ScalarFormat,
      parameters: BoundedStoredWordCutParameters
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "source-format" -> format.canonicalName,
      "word-width" -> parameters.wordWidth.toString,
      "minimum-right-width" -> parameters.minimumRightWidth.toString,
      "maximum-right-width" -> parameters.maximumRightWidth.toString)

  def splitter(
      format: ScalarFormat,
      parameters: BoundedStoredWordCutParameters
  ): ModuleContract = {
    check(format, parameters)
    ModuleContract(
      identity = splitterIdentity,
      displayName = "Runtime-bounded exact stored-word cut splitter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, word(format, parameters), beatData,
          "one stored-pattern word, a legal inclusive right-part width, and " +
            "is_valid; invalid input is canonical only when every other field " +
            "is zero"),
        PortContract(
          "out", PortDirection.Output, parts(format, parameters), beatData,
          "exact upper and lower stored-bit parts with canonical-zero unused " +
            "bits and the same legal right-part width; illegal or noncanonical " +
            "requests produce the all-zero invalid record")),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(joinerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = bindings(format, parameters))
  }

  def joiner(
      format: ScalarFormat,
      parameters: BoundedStoredWordCutParameters
  ): ModuleContract = {
    check(format, parameters)
    ModuleContract(
      identity = joinerIdentity,
      displayName = "Runtime-bounded exact stored-word cut joiner",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, parts(format, parameters), beatData,
          "one split-parts record produced by the reciprocal splitter; bits " +
            "above each selected logical width must be canonical zero"),
        PortContract(
          "out", PortDirection.Output, word(format, parameters), beatData,
          "exact reconstructed stored-pattern word and its selected width; " +
            "malformed or explicitly invalid parts produce the all-zero " +
            "invalid record")),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(splitterIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = bindings(format, parameters))
  }
}

/** Direct two-node graph proving that the public split record needs no shim. */
object BoundedStoredWordCutInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.bounded-stored-word-cut-round-trip")

  def roundTrip(
      format: ScalarFormat,
      parameters: BoundedStoredWordCutParameters
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val splitterContract =
      BoundedStoredWordCutContracts.splitter(format, parameters)
    val joinerContract =
      BoundedStoredWordCutContracts.joiner(format, parameters)
    val splitter = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("splitter", splitterContract),
      splitterContract)
    val joiner = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("joiner", joinerContract),
      joinerContract)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(splitter, joiner),
      Vector(ModuleInstanceEdge(
        splitter.identity, "out", joiner.identity, "in")))
  }
}
