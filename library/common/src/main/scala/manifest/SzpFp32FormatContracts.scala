/*
 * ReMoZ | manifest | SzpFp32FormatContracts
 *
 * Native contracts for the exact header and upstream width stage of SZp FP32.
 * - Method: upstreamWidth.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contracts for the exact header and upstream width stage of SZp FP32. */
object SzpFp32FormatContracts {
  val headerSerializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.szp-upstream-binary32-header-serializer")
  val headerParserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.szp-upstream-binary32-header-parser")
  val widthIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.szp.upstream-log2f-magnitude-width")

  val formatIdentity: String = SzpFp32CodecContracts.streamFormatIdentity
  val bytes: PayloadType.Bytes = PayloadType.Bytes(
    bytesPerBeat = 1, formatIdentity = Some(formatIdentity))

  private val header = PayloadType.Record(
    "modularhwcomp.record.szp-upstream-binary32-header",
    Vector(
      RecordParameterBinding("error-bound", "positive-finite-binary32-stored-bits"),
      RecordParameterBinding("first-index", "signed-int32-little-endian"),
      RecordParameterBinding("prefix-bytes", "16"),
      RecordParameterBinding("thread-count", "1"),
      RecordParameterBinding("thread-offset", "uint64-little-endian-zero")))
  private val signMagnitudeBlock = PayloadType.Record(
    "modularhwcomp.record.szp-signed-magnitude-block",
    Vector(
      RecordParameterBinding("inactive-lanes", "canonical-zero"),
      RecordParameterBinding("magnitude-format", ScalarFormat.UInt(32).canonicalName),
      RecordParameterBinding("negative-zero", "forbidden"),
      RecordParameterBinding("sign-format", ScalarFormat.UInt(1).canonicalName)))
  private val analyzedBlock = PayloadType.Record(
    "modularhwcomp.record.szp-upstream-analyzed-magnitude-block",
    Vector(
      RecordParameterBinding("inactive-lanes", "canonical-zero"),
      RecordParameterBinding("magnitude-format", ScalarFormat.UInt(32).canonicalName),
      RecordParameterBinding("width-definition", "int-log2f-uint32-maximum-plus-one")))
  private val firstIndex = PayloadType.Record(
    "modularhwcomp.record.szp-first-quantized-index",
    Vector(RecordParameterBinding("format", ScalarFormat.SInt(32).canonicalName)))
  private val parseConfig = PayloadType.Record(
    "modularhwcomp.record.szp-header-parse-config",
    Vector(RecordParameterBinding("source-item-count", "uint64-positive")))
  private val done = PayloadType.Record("modularhwcomp.record.frame-completion")
  private val status = PayloadType.Record("modularhwcomp.record.stream-status")

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val blockData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Block, OrderingSemantics.InOrder)
  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val pulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  val headerSerializer: ModuleContract = ModuleContract(
    identity = headerSerializerIdentity,
    displayName = "Exact selected upstream SZp binary32 header serializer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, header, configuration,
        "one positive finite nonzero binary32 absolute bound and positive source count"),
      PortContract("first", PortDirection.Input, firstIndex, frameData,
        "one signed q0 with frameStart asserted"),
      PortContract("out", PortDirection.Output, bytes, frameData,
        "exact 16-byte upstream one-thread LP64 prefix; stable under backpressure"),
      PortContract("done", PortDirection.Output, done, pulse,
        "one-cycle pulse when byte 15 is accepted")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(16),
    inverse = Some(headerParserIdentity),
    reuseScope = ReuseScope.FormatBoundary("szp"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "format" -> ScalarFormat.binary32.canonicalName,
      "prefix-bytes" -> "16",
      "stream-profile" -> formatIdentity),
    numericOperationPolicy = None)

  val headerParser: ModuleContract = ModuleContract(
    identity = headerParserIdentity,
    displayName = "Validating selected upstream SZp binary32 header parser",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, parseConfig, configuration,
        "known positive source count supplied out of band as required by upstream API"),
      PortContract("in", PortDirection.Input, bytes, frameData,
        "exact 16-byte prefix with canonical markers and zero one-thread offset"),
      PortContract("out", PortDirection.Output, header, frameData,
        "validated error-bound bits and signed q0; no partial metadata on error"),
      PortContract("error", PortDirection.Output, status, pulse,
        "one-cycle MalformedStream indication for a rejected prefix")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(headerSerializerIdentity),
    reuseScope = ReuseScope.FormatBoundary("szp"),
    elaborationParameters = headerSerializer.elaborationParameters,
    numericOperationPolicy = None)

  def upstreamWidth(maxBlockSize: Int = 64): ModuleContract = {
    require(maxBlockSize >= 1 && maxBlockSize <= 64)
    ModuleContract(
      identity = widthIdentity,
      displayName = "Upstream SZp log2f-compatible magnitude width detector",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BlockScheduling,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract("in", PortDirection.Input, signMagnitudeBlock, blockData,
          "one ordered block of 1..maxBlockSize signs and magnitudes; active magnitudes at most INT_MAX"),
        PortContract("out", PortDirection.Output, analyzedBlock, blockData,
          "same canonical block plus exact upstream int(log2f(max))+1 width in [0,32]")),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FamilyCore("szp"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "magnitude-format" -> ScalarFormat.UInt(32).canonicalName),
      numericOperationPolicy = None)
  }
}
