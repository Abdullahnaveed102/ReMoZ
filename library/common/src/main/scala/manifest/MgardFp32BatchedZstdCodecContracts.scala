/*
 * ReMoZ | manifest | MgardFp32BatchedZstdCodecContracts
 * Strict public contracts for the 4,096-sample MGARD batch profile.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict public contracts for the 4,096-sample MGARD batch profile. */
object MgardFp32BatchedZstdCodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64x64-linf-zstd-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64x64-linf-zstd-decompressor")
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
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val flag = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def build(
      identity: ModuleIdentity, inverse: ModuleIdentity,
      input: PayloadType, output: PayloadType, display: String,
      inputDescription: String, outputDescription: String,
      correctness: CorrectnessClass,
      policy: Option[NumericOperationPolicy]) = ModuleContract(
    identity = identity,
    displayName = display,
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract("cfg", PortDirection.Input,
        MgardFp32LinfQuantum64Contracts.request, cfg,
        "one positive finite FP32 tolerance applied to all 64 numerical units"),
      PortContract("in", PortDirection.Input, input, frame, inputDescription),
      PortContract("out", PortDirection.Output, output, frame, outputDescription),
      PortContract("busy", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.busy-flag"), flag,
        "high while the batch controller numerical core or Zstd backend owns the frame"),
      PortContract("error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), status,
        "one-shot configuration protocol numerical or backend error; the graph resets")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = correctness,
    maxOutputPerInput = None,
    inverse = Some(inverse),
    reuseScope = ReuseScope.FamilyCore("mgard"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "mgard-1.6.0-fp32-1d-64-linf",
      "backend-batch-bytes" -> "32768",
      "backend-batch-units" -> "64",
      "lossless-backend" -> "amd-vitis-zstd-rfc8878-compressed-32k",
      "numerical-unit-samples" -> "64",
      "source-items" -> "4096"),
    numericOperationPolicy = policy)

  val compressor: ModuleContract = build(
    compressorIdentity, decompressorIdentity, samples, compressed,
    "MGARD FP32 4,096-sample batched-Zstd compressor",
    "exactly 4,096 finite natural-order FP32 samples with global frame markers",
    "one independently decodable RFC 8878 frame for 64 canonical index units",
    CorrectnessClass.AbsoluteErrorBound(
      "every natural-order reconstruction absolute error <= tolerance_bits"),
    MgardFp32RawIndexCodecContracts.compressor.numericOperationPolicy)

  val decompressor: ModuleContract = build(
    decompressorIdentity, compressorIdentity, compressed, samples,
    "MGARD FP32 4,096-sample batched-Zstd decompressor",
    "one frame emitted by the reciprocal 32 KiB batch compressor",
    "exactly 4,096 bounded FP32 samples with one global frame boundary",
    CorrectnessClass.Exact,
    MgardFp32RawIndexCodecContracts.decompressor.numericOperationPolicy)
}
