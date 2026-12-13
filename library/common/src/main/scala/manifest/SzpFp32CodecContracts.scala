/*
 * ReMoZ | manifest | SzpFp32CodecContracts
 *
 * Strict complete-codec contracts for the selected upstream SZp FP32 profile.
 * - Methods: compressor, decompressor, roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict complete-codec contracts for the selected upstream SZp FP32 profile. */
object SzpFp32CodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.szp.upstream-binary32-block64-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.szp.upstream-binary32-block64-decompressor")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szp-upstream-binary32-block64-roundtrip")
  val streamFormatIdentity: String =
    "modularhwcomp.format.szp-upstream-fp32-abs-nonrandom-block64-one-thread-lp64"

  val bytes: PayloadType.Bytes = PayloadType.Bytes(
    bytesPerBeat = 1, formatIdentity = Some(streamFormatIdentity))
  private val sample = PayloadType.Scalar(
    ScalarFormat.binary32, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  private val compressorConfig = PayloadType.Record(
    "modularhwcomp.record.szp-upstream-binary32-codec-config",
    Vector(
      RecordParameterBinding("error-bound-format", "ieee-binary32"),
      RecordParameterBinding("frame-command", "v1")))
  private val frameCommand = PayloadType.Record(
    "modularhwcomp.record.frame-command",
    Vector(
      RecordParameterBinding("contract-version-bits", "8"),
      RecordParameterBinding("count-bits", "64"),
      RecordParameterBinding("element-bits-field-bits", "7"),
      RecordParameterBinding("flags-bits", "8"),
      RecordParameterBinding("frame-id-bits", "16")))
  private val result = PayloadType.Record(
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

  private def checked(maxFrameSamples: Int, moduleId: Int): Unit = {
    require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
    require(moduleId >= 0 && moduleId < (1 << 16))
  }
  private def parameters(
      maxFrameSamples: Int,
      moduleId: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "block-size" -> "64",
      "error-mode" -> "absolute",
      "max-frame-samples" -> maxFrameSamples.toString,
      "module-id" -> moduleId.toString,
      "scalar-format" -> ScalarFormat.binary32.canonicalName,
      "stream-format" -> streamFormatIdentity,
      "stream-mode" -> "non-random-access",
      "thread-count" -> "1")

  def compressor(
      maxFrameSamples: Int = 4096,
      moduleId: Int = 0x5350
  ): ModuleContract = {
    checked(maxFrameSamples, moduleId)
    ModuleContract(
      identity = compressorIdentity,
      displayName = "Complete selected upstream SZp binary32 compressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input, compressorConfig,
          configuration,
          "one exact source count in [1,maxFrameSamples], binary32 element " +
            "width, flags zero, and positive finite nonzero binary32 absolute " +
            "error bound"),
        PortContract("in", PortDirection.Input, sample, frameData,
          "finite binary32 stored patterns in order; binary32-rounded reciprocal " +
            "followed by binary64 multiply/truncate must produce signed int32 " +
            "indices and adjacent deltas in [-2147483647,2147483647]; exact " +
            "decoder reconstruction must satisfy the stored absolute bound"),
        PortContract("out", PortDirection.Output, bytes, frameData,
          "exact selected upstream SZp one-thread LP64 byte stream: binary32 " +
            "bound, zero thread offset, signed q0, then block-64 width, sign, " +
            "and two-region magnitude records; commit only on Success and " +
            "discard the entire prefix on any terminal error"),
        PortContract("result", PortDirection.Output, result, frameResult,
          "one retained terminal status with exact accepted sample and emitted " +
            "byte accounting; ErrorBoundViolation rejects upstream numeric " +
            "results that exceed the exact bound. A stalled offered output " +
            "beat retires before abort publication; no output follows abort")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = None,
      inverse = Some(decompressorIdentity),
      reuseScope = ReuseScope.FormatBoundary("szp"),
      elaborationParameters = parameters(maxFrameSamples, moduleId),
      numericOperationPolicy = None)
  }

  def decompressor(
      maxFrameSamples: Int = 4096,
      moduleId: Int = 0x5351
  ): ModuleContract = {
    checked(maxFrameSamples, moduleId)
    ModuleContract(
      identity = decompressorIdentity,
      displayName = "Complete selected upstream SZp binary32 decompressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input, frameCommand, configuration,
          "known original source count in [1,maxFrameSamples], optional exact " +
            "compressed byte count, binary32 element width, and flags zero"),
        PortContract("in", PortDirection.Input, bytes, frameData,
          "one complete selected upstream SZp one-thread LP64 byte stream"),
        PortContract("out", PortDirection.Output, sample, frameData,
          "one reconstructed binary32 stored pattern per source sample using " +
            "the exact upstream signed-index conversion and FP32 multiply; " +
            "commit only on Success and discard the entire prefix on any " +
            "terminal error"),
        PortContract("result", PortDirection.Output, result, frameResult,
          "one retained terminal status with exact input-byte and output-sample " +
            "accounting; an already offered stalled sample retires before " +
            "abort publication, no output follows abort, and the next frame " +
            "can proceed without external reset")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = None,
      inverse = Some(compressorIdentity),
      reuseScope = ReuseScope.FormatBoundary("szp"),
      elaborationParameters = parameters(maxFrameSamples, moduleId),
      numericOperationPolicy = None)
  }

  def roundTrip(
      maxFrameSamples: Int = 4096
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forward = compressor(maxFrameSamples)
    val inverse = decompressor(maxFrameSamples)
    val forwardEntry = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("compressor", forward), forward)
    val inverseEntry = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("decompressor", inverse), inverse)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(forwardEntry, inverseEntry),
      Vector(ModuleInstanceEdge(
        forwardEntry.identity, "out", inverseEntry.identity, "in")))
  }
}
