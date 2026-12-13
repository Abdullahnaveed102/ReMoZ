/*
 * ReMoZ | manifest | CountedByteSectionsContracts
 *
 * Native contracts for exact counted byte-section concatenation and splitting.
 * - Methods: concatenator, splitter, roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Native contracts for exact counted byte-section concatenation and splitting. */
object CountedByteSectionsContracts {
  val concatenatorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.format.counted-byte-section-concatenator")
  val splitterIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.format.counted-byte-section-splitter")

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val pulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def configPayload(
      sectionCount: Int,
      maxBytesPerSection: Int,
      frameIdBits: Int): PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.counted-byte-sections-config",
    Vector(
      RecordParameterBinding("frame-id-bits", frameIdBits.toString),
      RecordParameterBinding(
        "max-bytes-per-section", maxBytesPerSection.toString),
      RecordParameterBinding("section-count", sectionCount.toString)))

  private def bytePort(
      name: String,
      direction: PortDirection,
      description: String,
      payload: PayloadType.Bytes = PayloadType.Bytes(1)): PortContract =
    PortContract(name, direction, payload, frame, description)

  /** Section counts are a sideband contract, not a self-describing byte header. */
  private def countedFrame(
      sectionCount: Int,
      maxBytesPerSection: Int,
      frameIdBits: Int): PayloadType.Bytes = PayloadType.Bytes(
    1,
    Some(s"modularhwcomp.format.counted-byte-sections-sideband-v1-" +
      s"s$sectionCount-m$maxBytesPerSection-f$frameIdBits"))

  private def statusPorts(frameIdBits: Int): Vector[PortContract] = Vector(
    PortContract(
      "complete", PortDirection.Output,
      PayloadType.Scalar(modularhwcomp.api.ScalarFormat.UInt(frameIdBits),
        envelope = ScalarEnvelope.BareDecoupled), pulse,
      "one accepted-final-byte frame-id pulse"),
    PortContract(
      "error", PortDirection.Output,
      PayloadType.Record("modularhwcomp.record.stream-status"), pulse,
      "UnsupportedConfig for an empty/oversized command or ProtocolViolation " +
        "for a noncanonical section marker; partial output must be discarded"),
    PortContract(
      "busy", PortDirection.Output,
      PayloadType.Record("modularhwcomp.record.busy-flag"), status,
      "high while one ordered section set owns the service"))

  def concatenator(
      sectionCount: Int,
      maxBytesPerSection: Int,
      frameIdBits: Int = 16): ModuleContract = {
    require(sectionCount >= 2)
    require(maxBytesPerSection >= 1)
    require(frameIdBits >= 1)
    ModuleContract(
      identity = concatenatorIdentity,
      displayName = "Counted locally framed byte-section concatenator",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(2, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(PortContract(
        "cfg", PortDirection.Input,
        configPayload(sectionCount, maxBytesPerSection, frameIdBits),
        configuration,
        "frame id plus one exact byte count per ordered section")) ++
        (0 until sectionCount).map(index => bytePort(
          s"section_$index", PortDirection.Input,
          s"locally framed section $index; empty configured sections emit no beat")) ++
        Vector(bytePort(
          "out", PortDirection.Output,
          "one concatenated frame with a single global marker pair; " +
            "the exact section counts remain in cfg",
          countedFrame(sectionCount, maxBytesPerSection, frameIdBits))) ++
        statusPorts(frameIdBits),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(splitterIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-bytes-per-section" -> maxBytesPerSection.toString,
        "section-count" -> sectionCount.toString))
  }

  def splitter(
      sectionCount: Int,
      maxBytesPerSection: Int,
      frameIdBits: Int = 16): ModuleContract = {
    require(sectionCount >= 2)
    require(maxBytesPerSection >= 1)
    require(frameIdBits >= 1)
    ModuleContract(
      identity = splitterIdentity,
      displayName = "Counted globally framed byte-section splitter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(2, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          configPayload(sectionCount, maxBytesPerSection, frameIdBits),
          configuration,
          "frame id plus one exact byte count per ordered section"),
        bytePort(
          "in", PortDirection.Input,
          "one globally framed concatenation with the configured total length; " +
            "counts are supplied by cfg",
          countedFrame(sectionCount, maxBytesPerSection, frameIdBits))) ++
        (0 until sectionCount).map(index => bytePort(
          s"section_$index", PortDirection.Output,
          s"nonempty section $index with a fresh local marker pair")) ++
        statusPorts(frameIdBits),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(concatenatorIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-bytes-per-section" -> maxBytesPerSection.toString,
        "section-count" -> sectionCount.toString))
  }
}

object CountedByteSectionsInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.counted-byte-sections-round-trip")

  def roundTrip(
      sectionCount: Int,
      maxBytesPerSection: Int,
      frameIdBits: Int = 16):
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val concatenator = CountedByteSectionsContracts.concatenator(
      sectionCount, maxBytesPerSection, frameIdBits)
    val splitter = CountedByteSectionsContracts.splitter(
      sectionCount, maxBytesPerSection, frameIdBits)
    val concatEntry = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("concatenator", concatenator),
      concatenator)
    val splitEntry = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("splitter", splitter), splitter)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(concatEntry, splitEntry),
      Vector(ModuleInstanceEdge(
        concatEntry.identity, "out", splitEntry.identity, "in")))
  }
}
