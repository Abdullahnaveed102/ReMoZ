/*
 * ReMoZ | manifest | SperrFp32PweCodecContracts
 *
 * Strict complete-codec contracts for the pinned SPERR FP32 16x16 PWE pair.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict complete-codec contracts for the pinned SPERR FP32 16x16 PWE pair. */
object SperrFp32PweCodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.sperr.binary32-2d-16x16-pwe-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.sperr.binary32-2d-16x16-pwe-decompressor")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sperr-binary32-2d-16x16-pwe-roundtrip")

  val compressorConfig: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.sperr-binary32-pwe-compressor-config",
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("pwe_bits", ScalarFormat.binary64)))
  val decompressorConfig: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.sperr-binary32-pwe-decompressor-config",
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("input_bytes", ScalarFormat.UInt(13))))
  val samples: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary32, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  val bytes: PayloadType.Bytes = SperrFp32StreamFramingContracts.bytes
  val result: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1")))

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameResult = PortSemantics(
    PortRole.Status, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val parameters = ElaborationParameterBinding.canonical(
    "conditioner" -> "ordered-binary64-mean",
    "dimensions" -> "16x16",
    "entropy" -> "speck2d-plus-optional-speck1d-outliers",
    "error-mode" -> "pointwise-absolute",
    "reference-commit" -> "9f930a3970f86c8e390e135c97162b79a40d165b",
    "reference-tag" -> "v0.8.5",
    "scalar-format" -> ScalarFormat.binary32.canonicalName,
    "transform" -> "one-level-cdf9-7-rows-then-columns")

  val compressor: ModuleContract = ModuleContract(
    identity = compressorIdentity,
    displayName = "Complete official SPERR FP32 16x16 PWE compressor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, compressorConfig, configuration,
        "one frame identifier and positive finite binary64 pointwise error bound"),
      PortContract("in", PortDirection.Input, samples, frameData,
        "exactly 256 finite binary32 source samples in 16x16 row-major order " +
          "with one active lane and canonical whole-frame markers"),
      PortContract("out", PortDirection.Output, bytes, frameData,
        "one byte-exact SPERR v0.8.5 FP32 2D PWE stream for the selected profile"),
      PortContract("result", PortDirection.Output, result, frameResult,
        "one stable terminal result with exact source and compressed-byte counts")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.AbsoluteErrorBound("cfg.pwe_bits"),
    maxOutputPerInput = None,
    inverse = Some(decompressorIdentity),
    reuseScope = ReuseScope.PipelineRecipe("sperr"),
    elaborationParameters = parameters)

  val decompressor: ModuleContract = ModuleContract(
    identity = decompressorIdentity,
    displayName = "Complete official SPERR FP32 16x16 PWE decompressor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, decompressorConfig, configuration,
        "one frame identifier and either zero for marker-delimited input or the " +
          "exact compressed-byte count"),
      PortContract("in", PortDirection.Input, bytes, frameData,
        "one complete canonical selected-profile SPERR byte frame"),
      PortContract("out", PortDirection.Output, samples, frameData,
        "exactly 256 reconstructed binary32 samples in source order with the " +
          "PWE guarantee encoded by the validated frame"),
      PortContract("result", PortDirection.Output, result, frameResult,
        "one stable terminal result with exact accepted bytes and 256 outputs")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(256),
    inverse = Some(compressorIdentity),
    reuseScope = ReuseScope.PipelineRecipe("sperr"),
    elaborationParameters = parameters)

  def roundTrip: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forward = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("compressor", compressor), compressor)
    val inverse = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("decompressor", decompressor),
      decompressor)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(forward, inverse),
      Vector(ModuleInstanceEdge(forward.identity, "out", inverse.identity, "in")))
  }
}
