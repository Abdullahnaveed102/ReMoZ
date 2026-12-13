/*
 * ReMoZ | manifest | MgardFp32FrontEndCodecContracts
 * Complete reciprocal contracts before MGARD's selectable lossless backend.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Complete reciprocal contracts before MGARD's selectable lossless backend. */
object MgardFp32FrontEndCodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64-linf-front-end-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64-linf-front-end-decompressor")

  private val samples = PayloadType.Scalar(
    ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat)
  private val indices = PayloadType.Scalar(
    ScalarFormat.SInt(64), 1, ScalarEnvelope.FramedCodeBeat)
  private val cfg = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def contract(
      identity: ModuleIdentity,
      inverse: ModuleIdentity,
      input: PayloadType,
      output: PayloadType,
      displayName: String,
      inputDescription: String,
      outputDescription: String,
      numericPolicy: Option[NumericOperationPolicy],
      correctnessClass: CorrectnessClass): ModuleContract = ModuleContract(
    identity = identity,
    displayName = displayName,
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "cfg", PortDirection.Input,
        MgardFp32LinfQuantum64Contracts.request, cfg,
        "one positive finite nonzero FP32 absolute L-infinity tolerance"),
      PortContract("in", PortDirection.Input, input, frame, inputDescription),
      PortContract("out", PortDirection.Output, output, frame, outputDescription),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), status,
        "typed tolerance, frame, or arithmetic rejection; active graph resets")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = correctnessClass,
    maxOutputPerInput = Some(1),
    inverse = Some(inverse),
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-fp32-1d-64-linf",
      "backend-boundary" -> "signed-int64-coefficient-frame",
      "hierarchy-shapes" -> "2-3-5-9-17-33-64"),
    numericOperationPolicy = numericPolicy)

  val compressor: ModuleContract = contract(
    compressorIdentity,
    decompressorIdentity,
    samples,
    indices,
    "MGARD FP32 1-D transform and quantization front end",
    "exactly 64 finite natural-order FP32 samples",
    "exactly 64 official MGARD signed-int64 multilevel indices",
    MgardFp32CoefficientCodecContracts.quantizer.numericOperationPolicy,
    CorrectnessClass.AbsoluteErrorBound(
      "natural-order reconstruction absolute error <= tolerance_bits"))

  val decompressor: ModuleContract = contract(
    decompressorIdentity,
    compressorIdentity,
    indices,
    samples,
    "MGARD FP32 1-D dequantization and reconstruction front end",
    "exactly 64 signed-int64 indices from the selected profile",
    "exactly 64 bounded reconstructed FP32 samples in natural order",
    MgardFp32CoefficientCodecContracts.dequantizer.numericOperationPolicy,
    CorrectnessClass.Exact)
}
