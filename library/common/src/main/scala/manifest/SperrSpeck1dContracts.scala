/*
 * ReMoZ | manifest | SperrSpeck1dContracts
 *
 * Strict reciprocal contracts for SPERR's bounded uint8 outlier SPECK core.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict reciprocal contracts for SPERR's bounded uint8 outlier SPECK core. */
object SperrSpeck1dContracts {
  val encoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.speck1d-uint8-256-encoder")
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.speck1d-uint8-256-decoder")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sperr-speck1d-uint8-256-roundtrip")

  val coefficient: PayloadType.NumericRecord =
    SperrMidtreadQuantizationContracts.coefficient
  val stream: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.sperr-speck1d-stream",
    Vector(
      RecordParameterBinding("bit-order", "lsb-first"),
      RecordParameterBinding("coefficient-count", "256"),
      RecordParameterBinding("framing", "start-end-markers"),
      RecordParameterBinding("header-bytes", "9"),
      RecordParameterBinding("integer-bits", "8"),
      RecordParameterBinding("max-payload-bytes", "1024"),
      RecordParameterBinding("partition-order", "left-right")))
  val status: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.stream-status")

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val parameters = ElaborationParameterBinding.canonical(
    "algorithm" -> "sperr-v0.8.5-speck1d-int",
    "coefficient-count" -> "256",
    "integer-bits" -> "8")

  val encoder: ModuleContract = ModuleContract(
    identity = encoderIdentity,
    displayName = "SPERR exact 256-position uint8 SPECK1D encoder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.BitstreamEntropy,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("in", PortDirection.Input, coefficient, frameData,
        "exactly 256 canonical uint8 sign/magnitude correction positions"),
      PortContract("out", PortDirection.Output, stream, frameData,
        "official nine-byte header followed by an LSB-first SPECK1D payload"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "typed pulse for malformed framing, noncanonical zero, or capacity")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(decoderIdentity),
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = parameters)

  val decoder: ModuleContract = ModuleContract(
    identity = decoderIdentity,
    displayName = "SPERR exact 256-position uint8 SPECK1D decoder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.BitstreamEntropy,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("in", PortDirection.Input, stream, frameData,
        "one complete canonical bounded SPERR SPECK1D substream"),
      PortContract("out", PortDirection.Output, coefficient, frameData,
        "256 official lower-midpoint progressive correction positions"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "typed pulse for malformed framing, header, or payload length")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(encoderIdentity),
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = parameters)

  def roundTrip: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forward = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("encoder", encoder), encoder)
    val inverse = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("decoder", decoder), decoder)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(forward, inverse),
      Vector(ModuleInstanceEdge(forward.identity, "out", inverse.identity, "in")))
  }
}
