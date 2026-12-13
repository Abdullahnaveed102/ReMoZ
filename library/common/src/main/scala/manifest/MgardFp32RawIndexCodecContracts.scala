/*
 * ReMoZ | manifest | MgardFp32RawIndexCodecContracts
 * Complete reciprocal MGARD contracts at the raw signed-index byte boundary.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Complete reciprocal MGARD contracts at the raw signed-index byte boundary. */
object MgardFp32RawIndexCodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64-linf-raw-index-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64-linf-raw-index-decompressor")

  private val samples = PayloadType.Scalar(
    ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat)
  private val rawIndices = PayloadType.Bytes(
    1,
    Some(ScalarFormatLittleEndian.byteFormatIdentity(ScalarFormat.SInt(64))))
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
      correctness: CorrectnessClass,
      numericPolicy: Option[NumericOperationPolicy],
      maxOutputPerInput: Int): ModuleContract =
    ModuleContract(
      identity = identity,
      displayName = displayName,
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          MgardFp32LinfQuantum64Contracts.request, cfg,
          "one positive finite FP32 absolute L-infinity tolerance"),
        PortContract("in", PortDirection.Input, input, frame, inputDescription),
        PortContract("out", PortDirection.Output, output, frame, outputDescription),
        PortContract(
          "error", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.stream-status"), status,
          "one-shot configuration, arithmetic, lane-count, or frame-marker error; the active graph resets")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = correctness,
      maxOutputPerInput = Some(maxOutputPerInput),
      inverse = Some(inverse),
      reuseScope = ReuseScope.FamilyCore("mgard"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "algorithm" -> "mgard-1.6.0-fp32-1d-64-linf",
        "payload" -> "64-signed-int64-little-endian-indices",
        "payload-bytes" -> "512"),
      numericOperationPolicy = numericPolicy)

  val compressor: ModuleContract = contract(
    compressorIdentity,
    decompressorIdentity,
    samples,
    rawIndices,
    "MGARD FP32 raw-index compressor",
    "exactly 64 finite natural-order FP32 samples",
    "exactly 512 bytes containing the official 64 signed-int64 indices",
    CorrectnessClass.AbsoluteErrorBound(
      "natural-order reconstruction absolute error <= tolerance_bits"),
    MgardFp32FrontEndCodecContracts.compressor.numericOperationPolicy,
    maxOutputPerInput = 8)

  val decompressor: ModuleContract = contract(
    decompressorIdentity,
    compressorIdentity,
    rawIndices,
    samples,
    "MGARD FP32 raw-index decompressor",
    "exactly 512 canonical bytes containing 64 signed-int64 indices",
    "exactly 64 bounded reconstructed FP32 samples in natural order",
    CorrectnessClass.Exact,
    MgardFp32FrontEndCodecContracts.decompressor.numericOperationPolicy,
    maxOutputPerInput = 1)
}
