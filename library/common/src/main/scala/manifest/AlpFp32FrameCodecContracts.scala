/*
 * ReMoZ | manifest | AlpFp32FrameCodecContracts
 *
 * Native schema-1.7 contracts for the pinned ALP FP32 row-group profile.
 * - Methods: compressor, decompressor, roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.7 contracts for the pinned ALP FP32 row-group profile.
  *
  * ALP's upstream repository exposes compression primitives rather than a
  * canonical file grammar. These contracts therefore identify the exact
  * project ALP1 byte grammar separately from the reference algorithm.
  */
object AlpFp32FrameCodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.alp.binary32-rowgroup4096-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.alp.binary32-rowgroup4096-decompressor")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.alp-binary32-rowgroup4096-roundtrip")

  val streamFormatIdentity: String =
    "modularhwcomp.format.alp1-binary32-adaptive-rowgroup4096-lsb"

  val bytes: PayloadType.Bytes = PayloadType.Bytes(
    bytesPerBeat = 1,
    formatIdentity = Some(streamFormatIdentity))

  private val samples = PayloadType.Scalar(
    ScalarFormat.binary32,
    lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  private val command = PayloadType.Record(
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
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)
  private val frameResult = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)

  private def checkedModuleId(moduleId: Int): Int = {
    require(moduleId >= 0 && moduleId < (1 << 16),
      "ALP FP32 frame moduleId must fit UInt16")
    moduleId
  }

  private def parameters(moduleId: Int): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "frame-samples" -> "4096",
      "module-id" -> checkedModuleId(moduleId).toString,
      "reference-commit" -> "31ca0ed11c93c99d3f5b5c30e01a3e1c3832d3ce",
      "scalar-format" -> ScalarFormat.binary32.canonicalName,
      "stream-format" -> streamFormatIdentity,
      "vector-samples" -> "1024")

  def compressor(moduleId: Int = 780): ModuleContract = {
    checkedModuleId(moduleId)
    ModuleContract(
      identity = compressorIdentity,
      displayName = "Complete pinned ALP binary32 row-group compressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          command,
          configuration,
          "one current-version FrameCommand with known equal 4096-sample " +
            "input/source extents, elementBits 32, unsigned stored-pattern " +
            "transport, and flags zero"),
        PortContract(
          "in",
          PortDirection.Input,
          samples,
          frameData,
          "exactly 4096 binary32 stored patterns with one active lane and " +
            "canonical full-frame markers"),
        PortContract(
          "out",
          PortDirection.Output,
          bytes,
          frameData,
          "one canonical project ALP1 scalar-byte frame: exact upstream ALP " +
            "decimal or ALP-RD selection and coding semantics wrapped by the " +
            "project-owned reciprocal byte grammar"),
        PortContract(
          "result",
          PortDirection.Output,
          result,
          frameResult,
          "one stable terminal result; Success reports 4096 accepted samples, " +
            "the exact transferred byte count, and four committed vectors")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(decompressorIdentity),
      reuseScope = ReuseScope.FormatBoundary("alp"),
      elaborationParameters = parameters(moduleId),
      numericOperationPolicy = None)
  }

  def decompressor(moduleId: Int = 781): ModuleContract = {
    checkedModuleId(moduleId)
    ModuleContract(
      identity = decompressorIdentity,
      displayName = "Complete pinned ALP1 binary32 row-group decompressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          command,
          configuration,
          "one current-version FrameCommand with known 4096-sample source " +
            "extent, optional exact compressed-byte extent, elementBits 32, " +
            "unsigned stored-pattern transport, and flags zero"),
        PortContract(
          "in",
          PortDirection.Input,
          bytes,
          frameData,
          "one complete canonical project ALP1 scalar-byte frame with exact " +
            "outer markers; each vector is validated atomically before replay"),
        PortContract(
          "out",
          PortDirection.Output,
          samples,
          frameData,
          "exactly 4096 source-order binary32 stored patterns, one per beat, " +
            "with markers rederived for the full frame"),
        PortContract(
          "result",
          PortDirection.Output,
          result,
          frameResult,
          "one stable terminal result with exact compressed input bytes, 4096 " +
            "recovered samples, 16384 reconstructed bytes, and four vectors")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(compressorIdentity),
      reuseScope = ReuseScope.FormatBoundary("alp"),
      elaborationParameters = parameters(moduleId),
      numericOperationPolicy = None)
  }

  def roundTrip(
      compressorModuleId: Int = 780,
      decompressorModuleId: Int = 781
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forwardContract = compressor(compressorModuleId)
    val inverseContract = decompressor(decompressorModuleId)
    val forward = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "compressor", forwardContract),
      forwardContract)
    val inverse = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "decompressor", inverseContract),
      inverseContract)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(forward, inverse),
      Vector(ModuleInstanceEdge(
        forward.identity, "out", inverse.identity, "in")))
  }
}
