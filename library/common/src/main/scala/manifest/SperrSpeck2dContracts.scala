/*
 * ReMoZ | manifest | SperrSpeck2dContracts
 *
 * Strict reciprocal contracts for the selected SPERR v0.8.5 SPECK2D core.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict reciprocal contracts for the selected SPERR v0.8.5 SPECK2D core. */
object SperrSpeck2dContracts {
  val encoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.speck2d-uint16-16x16-encoder")
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.speck2d-uint16-16x16-decoder")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sperr-speck2d-uint16-16x16-roundtrip")

  val coefficient: PayloadType.NumericRecord =
    SperrMidtreadQuantizationContracts.coefficient
  val stream: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.sperr-speck2d-stream",
    Vector(
      RecordParameterBinding("bit-order", "lsb-first"),
      RecordParameterBinding("coefficient-count", "256"),
      RecordParameterBinding("framing", "start-end-markers"),
      RecordParameterBinding("header-bytes", "9"),
      RecordParameterBinding("height", "16"),
      RecordParameterBinding("integer-bits", "16"),
      RecordParameterBinding("max-payload-bytes", "4096"),
      RecordParameterBinding("partition-order", "qccpack-br-bl-tr-tl"),
      RecordParameterBinding("width", "16")))
  val status: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.stream-status")

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val parameters = ElaborationParameterBinding.canonical(
    "algorithm" -> "sperr-v0.8.5-speck2d-int",
    "bit-order" -> "lsb-first",
    "coefficient-count" -> "256",
    "height" -> "16",
    "integer-bits" -> "16",
    "width" -> "16")

  val encoder: ModuleContract = ModuleContract(
    identity = encoderIdentity,
    displayName = "SPERR exact 16x16 uint16 SPECK2D encoder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.BitstreamEntropy,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("in", PortDirection.Input, coefficient, frameData,
        "exactly 256 canonical uint16 sign/magnitude coefficients"),
      PortContract("out", PortDirection.Output, stream, frameData,
        "official nine-byte header followed by an LSB-first SPECK2D payload"),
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
    displayName = "SPERR exact 16x16 uint16 SPECK2D decoder",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.BitstreamEntropy,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("in", PortDirection.Input, stream, frameData,
        "one complete canonical bounded SPERR SPECK2D substream"),
      PortContract("out", PortDirection.Output, coefficient, frameData,
        "256 official lower-midpoint progressive sign/magnitude values"),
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
