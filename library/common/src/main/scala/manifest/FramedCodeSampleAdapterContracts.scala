/*
 * ReMoZ | manifest | FramedCodeSampleAdapterContracts
 *
 * Native contracts for exact one-lane CodeBeat/SampleBeat envelope changes.
 * - Methods: codeToSample, sampleToCode.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contracts for exact one-lane CodeBeat/SampleBeat envelope changes. */
object FramedCodeSampleAdapterContracts {
  val codeToSampleIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-code-to-sample")
  val sampleToCodeIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-sample-to-code")

  private val frame = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)

  private def scalar(format: ScalarFormat, envelope: ScalarEnvelope) =
    PayloadType.Scalar(format, 1, envelope)

  private def contract(
      identity: ModuleIdentity,
      inverse: ModuleIdentity,
      format: ScalarFormat,
      inputEnvelope: ScalarEnvelope,
      outputEnvelope: ScalarEnvelope,
      displayName: String): ModuleContract = ModuleContract(
    identity = identity,
    displayName = displayName,
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, scalar(format, inputEnvelope), frame,
        "one active lane per beat with canonical frame markers"),
      PortContract(
        "out", PortDirection.Output, scalar(format, outputEnvelope), frame,
        "the exact stored bits, item count, order, and frame markers"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), status,
        "next-cycle ProtocolViolation for lane-count or marker errors; local frame state resets")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(inverse),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = ElaborationParameterBinding.canonical(
      "format" -> format.canonicalName,
      "lanes" -> "1"))

  def codeToSample(format: ScalarFormat): ModuleContract = contract(
    codeToSampleIdentity,
    sampleToCodeIdentity,
    format,
    ScalarEnvelope.FramedCodeBeat,
    ScalarEnvelope.FramedSampleBeat,
    "Exact framed code-to-sample envelope adapter")

  def sampleToCode(format: ScalarFormat): ModuleContract = contract(
    sampleToCodeIdentity,
    codeToSampleIdentity,
    format,
    ScalarEnvelope.FramedSampleBeat,
    ScalarEnvelope.FramedCodeBeat,
    "Exact framed sample-to-code envelope adapter")
}
