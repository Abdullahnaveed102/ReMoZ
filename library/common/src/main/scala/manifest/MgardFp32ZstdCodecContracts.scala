/*
 * ReMoZ | manifest | MgardFp32ZstdCodecContracts
 * Public contracts for the complete MGARD FP32 plus compressed-Zstd profile.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Public contracts for the complete MGARD FP32 plus compressed-Zstd profile. */
object MgardFp32ZstdCodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64-linf-zstd-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64-linf-zstd-decompressor")

  private val samples = PayloadType.Scalar(
    ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat)
  private val compressed = PayloadType.Bytes(
    1, Some(ZstdCompressedBackendContracts.formatIdentity))
  private val cfg = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val combinational = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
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
      numericPolicy: Option[NumericOperationPolicy]): ModuleContract =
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
          "busy", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.busy-flag"), combinational,
          "high while either the MGARD front end or Zstd backend owns a frame"),
        PortContract(
          "error", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.stream-status"), status,
          "one-shot MGARD, canonical-stream, or physical-backend error; the complete graph resets")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = correctness,
      maxOutputPerInput = None,
      inverse = Some(inverse),
      reuseScope = ReuseScope.FamilyCore("mgard"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "algorithm" -> "mgard-1.6.0-fp32-1d-64-linf",
        "coefficient-payload" -> "64-signed-int64-little-endian-indices",
        "lossless-backend" -> "amd-vitis-zstd-rfc8878-compressed-32k",
        "source-items" -> "64"),
      numericOperationPolicy = numericPolicy)

  val compressor: ModuleContract = contract(
    compressorIdentity,
    decompressorIdentity,
    samples,
    compressed,
    "Complete MGARD FP32 compressed-Zstd compressor",
    "exactly 64 finite natural-order FP32 samples",
    "one independently decodable compressed RFC 8878 frame",
    CorrectnessClass.AbsoluteErrorBound(
      "natural-order reconstruction absolute error <= tolerance_bits"),
    MgardFp32RawIndexCodecContracts.compressor.numericOperationPolicy)

  val decompressor: ModuleContract = contract(
    decompressorIdentity,
    compressorIdentity,
    compressed,
    samples,
    "Complete MGARD FP32 compressed-Zstd decompressor",
    "one frame emitted by the reciprocal compressor",
    "exactly 64 bounded reconstructed FP32 samples in natural order",
    CorrectnessClass.Exact,
    MgardFp32RawIndexCodecContracts.decompressor.numericOperationPolicy)
}
