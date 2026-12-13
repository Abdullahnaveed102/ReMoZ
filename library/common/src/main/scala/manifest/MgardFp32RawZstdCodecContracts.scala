/*
 * ReMoZ | manifest | MgardFp32RawZstdCodecContracts
 * Public reciprocal contracts for the corrected bounded MGARD raw-Zstd profile.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Public reciprocal contracts for the corrected bounded MGARD raw-Zstd profile. */
object MgardFp32RawZstdCodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64-linf-raw-zstd-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.mgard.fp32-1d-64-linf-raw-zstd-decompressor")

  private val samples = PayloadType.Scalar(
    ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat)
  private val encoded = PayloadType.Bytes(
    1, Some(ZstdRawFrameContracts.formatIdentity))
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
        PortContract("cfg", PortDirection.Input,
          MgardFp32LinfQuantum64Contracts.request, cfg,
          "one positive finite FP32 absolute L-infinity tolerance"),
        PortContract("in", PortDirection.Input, input, frame, inputDescription),
        PortContract("out", PortDirection.Output, output, frame, outputDescription),
        PortContract("busy", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.busy-flag"), combinational,
          "high while either child owns the fixed-size transaction"),
        PortContract("error", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.stream-status"), status,
          "one-shot MGARD or raw-Zstd framing error; the complete graph resets")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = correctness,
      maxOutputPerInput = None,
      inverse = Some(inverse),
      reuseScope = ReuseScope.FamilyCore("mgard"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "algorithm" -> "mgard-1.6.0-fp32-1d-64-linf",
        "coefficient-payload" -> "64-signed-int64-little-endian-indices",
        "frame-bytes" -> "528",
        "lossless-backend" -> "zstd-rfc8878-one-raw-block",
        "source-items" -> "64"),
      numericOperationPolicy = numericPolicy)

  val compressor: ModuleContract = contract(
    compressorIdentity, decompressorIdentity, samples, encoded,
    "MGARD FP32 bounded raw-Zstd compressor",
    "exactly 64 finite natural-order FP32 samples",
    "one independently decodable 528-byte RFC 8878 raw-block frame",
    CorrectnessClass.AbsoluteErrorBound(
      "natural-order reconstruction absolute error <= tolerance_bits"),
    MgardFp32RawIndexCodecContracts.compressor.numericOperationPolicy)

  val decompressor: ModuleContract = contract(
    decompressorIdentity, compressorIdentity, encoded, samples,
    "MGARD FP32 bounded raw-Zstd decompressor",
    "one exact 528-byte frame emitted by the reciprocal compressor",
    "exactly 64 bounded reconstructed FP32 samples in natural order",
    CorrectnessClass.Exact,
    MgardFp32RawIndexCodecContracts.decompressor.numericOperationPolicy)
}
