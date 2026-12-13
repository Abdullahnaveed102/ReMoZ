/*
 * ReMoZ | manifest | CcsdsMappedBlockReplayContracts
 *
 * Native contracts for the retained mapped block and CCSDS replay parent.
 * - Methods: mappedBlock, descriptor, readRequest.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{MappedBlockArtifactWidths, RiceFieldWidths, RiceRawBlockOptionCostWidths}

/** Native contracts for the retained mapped block and CCSDS replay parent. */
object CcsdsMappedBlockReplayContracts {
  val storeIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.storage.mapped-block-artifact-store-addressed")
  val schedulerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.ccsds121.rice-mapped-block-replay-scheduler")
  val ownerSchedulerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.ccsds121.mapped-owner-replay-scheduler")

  val mappedBlockSchema =
    "modularhwcomp.record.reference-plus-mapped-residual-block"
  val descriptorSchema =
    "modularhwcomp.record.mapped-block-artifact-descriptor"
  val readRequestSchema =
    "modularhwcomp.record.mapped-block-artifact-read-request"
  val readResponseSchema =
    "modularhwcomp.record.mapped-block-artifact-read-response"
  val releaseSchema =
    "modularhwcomp.record.mapped-block-artifact-release"
  val completionSchema =
    "modularhwcomp.record.rice-mapped-block-replay-completion"

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val blockConfig = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Block, OrderingSemantics.InOrder)
  private val blockMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Block, OrderingSemantics.InOrder)
  private val addressedRequest = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
  private val addressedResponse = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.InOrder)
  private val frameConfig = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val pulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Block, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Block, OrderingSemantics.InOrder)
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private def checked(
      format: ScalarFormat,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int,
      optionIdBits: Int = 4): ScalarFormat.UInt = {
    require(format != null, "mapped block replay format cannot be null")
    val integer = format match {
      case value: ScalarFormat.UInt => value
      case _ => throw new IllegalArgumentException(
        "mapped block replay requires an unsigned integer code format")
    }
    MappedBlockArtifactWidths.requireParameters(integer.storageBits, maxCodes)
    RiceFieldWidths.requireParameters(
      integer.storageBits, maxCodes, maxK, frameIdBits)
    RiceRawBlockOptionCostWidths.requireParameters(
      integer.storageBits, maxCodes + 1, maxK, optionIdBits)
    require(frameIdBits == 16,
      "BlockTag-backed mapped replay requires frameIdBits=16")
    integer
  }

  private def record(
      schema: String,
      bindings: (String, String)*): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    })

  private def common(
      format: ScalarFormat.UInt,
      maxCodes: Int): Vector[(String, String)] = Vector(
    "max-codes" -> maxCodes.toString,
    "sample-bits" -> format.storageBits.toString,
    "source-format" -> format.canonicalName)

  def mappedBlock(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16): PayloadType.FramedNumericRecord = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    PayloadType.FramedNumericRecord(
      mappedBlockSchema,
      Vector(NumericRecordField("code", integer)),
      lanes = 1,
      parameters = Vector(
        RecordParameterBinding("frame-domain",
          "one-local-reference-then-zero-or-more-mapped-residuals"),
        RecordParameterBinding("max-codes", maxCodes.toString),
        RecordParameterBinding("source-format", integer.canonicalName)))
  }

  def descriptor(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(descriptorSchema, (common(integer, maxCodes) ++ Vector(
      "fields" ->
        "full-block-tag-reference-mapped-count-artifact-available-selection-status",
      "ownership" ->
        "successful-descriptor-transfer-until-exact-full-tag-release",
      "reference-storage" -> "scalar-register",
      "residual-storage" -> "addressed-sync-memory")): _*)
  }

  def readRequest(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(readRequestSchema, (common(integer, maxCodes) ++ Vector(
      "address-bits" ->
        MappedBlockArtifactWidths.addressBits(maxCodes).toString,
      "address-kind" -> "mapped-residual-position",
      "identity" -> "exact-full-block-tag")): _*)
  }

  def readResponse(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(readResponseSchema, (common(integer, maxCodes) ++ Vector(
      "address-bits" ->
        MappedBlockArtifactWidths.addressBits(maxCodes).toString,
      "fields" -> "full-block-tag-position-mapped-value",
      "response-order" -> "one-outstanding-request-in-order")): _*)
  }

  def release(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(releaseSchema, (common(integer, maxCodes) ++ Vector(
      "fields" -> "full-block-tag",
      "ownership-rule" -> "exact-full-tag-after-read-drain")): _*)
  }

  def completion(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16): PayloadType.Record = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    record(completionSchema, (common(integer, maxCodes) ++ Vector(
      "fields" -> "frame-id-block-index-selected-raw-selected-k",
      "qualification" -> "last-selected-source-code-accepted",
      "release-rule" -> "does-not-release-store-or-drain-downstream")): _*)
  }

  private def parameters(
      format: ScalarFormat.UInt,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int,
      optionIdBits: Int = 4): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> format.canonicalName,
      "frame-id-bits" -> frameIdBits.toString,
      "lanes" -> "1",
      "max-codes" -> maxCodes.toString,
      "max-k" -> maxK.toString,
      "option-id-bits" -> optionIdBits.toString)

  def store(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      frameIdBits: Int = 16): ModuleContract = {
    val integer = checked(format, maxCodes, maxK, frameIdBits)
    ModuleContract(
      storeIdentity,
      "Addressed reference-plus-mapped-residual artifact owner",
      ContractSchema.moduleContract17,
      SchemaRevision(1, 0),
      ModuleCategory.StorageBuffering,
      InterfaceProfile.AddressedStore,
      Vector(
        PortContract("cfg", PortDirection.Input,
          RawBlockArtifactStoreContracts.blockTag(maxCodes + 1), blockConfig,
          "one full BlockTag; itemCount is the reference plus residual count"),
        PortContract("in", PortDirection.Input,
          mappedBlock(integer, maxCodes, maxK, frameIdBits), frameData,
          "exactly itemCount local-frame one-code beats; the first is reference"),
        PortContract("descriptor", PortDirection.Output,
          descriptor(integer, maxCodes, maxK, frameIdBits), blockMetadata,
          "one atomic owning or non-owning outcome, stable until accepted"),
        PortContract("read", PortDirection.Input,
          readRequest(integer, maxCodes, maxK, frameIdBits), addressedRequest,
          "one exact-tag residual request may be outstanding; reads fence release"),
        PortContract("read_out", PortDirection.Output,
          readResponse(integer, maxCodes, maxK, frameIdBits), addressedResponse,
          "the exact tagged residual and position, stable under backpressure"),
        PortContract("release", PortDirection.Input,
          release(integer, maxCodes, maxK, frameIdBits), blockConfig,
          "exact full tag frees a live artifact only after read drain"),
        PortContract("error", PortDirection.Output,
          errorPayload, pulse,
          "UnsupportedConfig or ProtocolViolation; invalid live access preserves ownership"),
        PortContract("busy", PortDirection.Output,
          busyPayload, status,
          "high from accepted configuration through exact release")),
      StateScope.Block,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      None,
      None,
      ReuseScope.GenericPrimitive,
      parameters(integer, maxCodes, maxK, frameIdBits))
  }

  def scheduler(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      optionIdBits: Int = 4,
      frameIdBits: Int = 16): ModuleContract = {
    val integer = checked(
      format, maxCodes, maxK, frameIdBits, optionIdBits)
    ModuleContract(
      schedulerIdentity,
      "CCSDS raw-or-Rice mapped-block replay scheduler",
      ContractSchema.moduleContract17,
      SchemaRevision(1, 0),
      ModuleCategory.ProtocolController,
      InterfaceProfile.ProtocolControl,
      Vector(
        PortContract("descriptor", PortDirection.Input,
          descriptor(integer, maxCodes, maxK, frameIdBits), blockMetadata,
          "one successful owner descriptor; zero-residual blocks are unsupported"),
        PortContract("read", PortDirection.Output,
          readRequest(integer, maxCodes, maxK, frameIdBits), addressedRequest,
          "one store request at a time across analysis and selected replay phases"),
        PortContract("read_in", PortDirection.Input,
          readResponse(integer, maxCodes, maxK, frameIdBits), addressedResponse,
          "exact tag and requested position are verified before child transfer"),
        PortContract("decision", PortDirection.Output,
          CcsdsPreprocessorContracts.optionCostResult(
            integer, maxCodes + 1, maxK, optionIdBits), blockMetadata,
          "one exact raw-versus-split result accepted before format configuration"),
        PortContract("format_cfg", PortDirection.Output,
          CcsdsBasicBlockContracts.formatConfig(
            integer, maxCodes, maxK, frameIdBits), frameConfig,
          "one selected mode, k, reference, residual count, and frame identity"),
        PortContract("unary_cfg", PortDirection.Output,
          CcsdsRiceFieldContracts.fieldConfig(
            integer, maxCodes, maxK, frameIdBits), frameConfig,
          "split mode only; independently acknowledged before quotient replay"),
        PortContract("remainder_cfg", PortDirection.Output,
          CcsdsRiceFieldContracts.fieldConfig(
            integer, maxCodes, maxK, frameIdBits), frameConfig,
          "split mode only; independently acknowledged before remainder replay"),
        PortContract("raw", PortDirection.Output,
          CcsdsRiceSplitJoinContracts.mappedFrame(
            integer, maxCodes, maxK, frameIdBits), frameData,
          "one residual replay only when raw wins"),
        PortContract("quotient", PortDirection.Output,
          CcsdsRiceFieldContracts.quotientFrame(
            integer, maxCodes, maxK, frameIdBits), frameData,
          "complete q=value>>k frame before any remainder output"),
        PortContract("remainder", PortDirection.Output,
          CcsdsRiceFieldContracts.remainderFrame(
            integer, maxCodes, maxK, frameIdBits), frameData,
          "second replay emits r=value&(2^k-1), including zero codes for k=0"),
        PortContract("complete", PortDirection.Output,
          completion(integer, maxCodes, maxK, frameIdBits), pulse,
          "one pulse after final selected source-code acceptance; parent retains store ownership"),
        PortContract("error", PortDirection.Output,
          errorPayload, pulse,
          "invalid descriptors or responses and child faults abort without completion"),
        PortContract("busy", PortDirection.Output,
          busyPayload, status,
          "high from descriptor acceptance through replay completion or abort")),
      StateScope.Block,
      StallBehavior.InternallyReserved,
      CorrectnessClass.Exact,
      None,
      None,
      ReuseScope.FormatBoundary("ccsds121-basic"),
      parameters(integer, maxCodes, maxK, frameIdBits, optionIdBits))
  }

  private def entry(
      key: String,
      contract: ModuleContract): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract), contract)

  /** Direct three-edge ownership graph; capture and release remain external. */
  def ownerAndScheduler(
      format: ScalarFormat,
      maxCodes: Int = 63,
      maxK: Int = 13,
      optionIdBits: Int = 4,
      frameIdBits: Int = 16
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val owner = entry("owner",
      store(format, maxCodes, maxK, frameIdBits))
    val replay = entry("scheduler",
      scheduler(format, maxCodes, maxK, optionIdBits, frameIdBits))
    ModuleInstanceGraph.build(
      ownerSchedulerIdentity,
      Vector(owner, replay),
      Vector(
        ModuleInstanceEdge(
          owner.identity, "descriptor", replay.identity, "descriptor"),
        ModuleInstanceEdge(
          replay.identity, "read", owner.identity, "read"),
        ModuleInstanceEdge(
          owner.identity, "read_out", replay.identity, "read_in")))
  }
}
