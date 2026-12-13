/*
 * ReMoZ | manifest | Binary32OddLatticeFrameDecompressorContracts
 *
 * Native schema-1.7 contracts for the complete scalar-byte BOL1 inverse.
 * - Methods: decompressor, controller.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contracts for the complete scalar-byte BOL1 inverse. */
object Binary32OddLatticeFrameDecompressorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.binary32-odd-lattice-bol1-frame-decompressor"
  )
  val controllerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-frame-decompressor-controller"
  )

  private val streamStatus =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyFlag =
    PayloadType.Record("modularhwcomp.record.busy-flag")
  val result: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1"))
  )

  private val frameConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameResult = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameMetadata = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val blockMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockDecision = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Block,
    OrderingSemantics.Unordered
  )
  private val blockBusy = PortSemantics(
    PortRole.Status,
    TransferProtocol.Combinational,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 64,
      "BOL1 frame decompressor block capacity must be in [1, 64]"
    )
    maxBlockSize
  }

  private def checkedModuleId(moduleId: Int): Int = {
    require(
      moduleId >= 0 && moduleId < (1 << 16),
      "BOL1 frame decompressor moduleId must fit UInt16"
    )
    moduleId
  }

  /** Exact public FrameCommand specialization accepted by this inverse. */
  val command: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.frame-command",
    Vector(
      RecordParameterBinding("count-domain", "compressed-byte"),
      RecordParameterBinding("element-bits", "32"),
      RecordParameterBinding("flags", "0"),
      RecordParameterBinding("input-count-domain", "unknown-or-uint64-at-least-20"),
      RecordParameterBinding("signed-data", "false"),
      RecordParameterBinding("source-count-domain", "unknown-or-equal-bol1-header")
    ).sortBy(_.name)
  )

  val bytes: PayloadType.Bytes = Binary32OddLatticeFrameHeaderContracts.bytes
  val reconstructed: PayloadType.Scalar =
    Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.reconstructed

  private def parameters(
      maxBlockSize: Int,
      moduleId: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> ScalarFormat.binary32.canonicalName,
      "header-bytes" -> Binary32OddLatticeFrameHeaderContracts.headerBytes.toString,
      "internal-block-inverse" ->
        Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.identity.value,
      "internal-header-parser" ->
        Binary32OddLatticeFrameHeaderContracts.parserIdentity.value,
      "known-input-envelope-validation" ->
        "registered-one-bit-end-and-exhausted-witnesses",
      "max-block-size" -> checkedCapacity(maxBlockSize).toString,
      "module-id" -> checkedModuleId(moduleId).toString,
      "serialized-block-scheduling" -> "one-private-artifact-at-a-time"
    )

  /** Complete external compressed-frame to binary32-sample boundary. */
  def decompressor(
      maxBlockSize: Int = 64,
      moduleId: Int = 741
  ): ModuleContract = {
    checkedCapacity(maxBlockSize)
    checkedModuleId(moduleId)
    ModuleContract(
      identity = identity,
      displayName = "Complete binary32 odd-lattice BOL1 frame decompressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          command,
          frameConfiguration,
          "one independently accepted FrameCommand: contractVersion must be the " +
            "current protocol revision, elementBits must be 32, signedData false, " +
            "flags zero, and a known compressed-byte inputItemCount must be at " +
            "least the 20-byte BOL1 header; a known sourceItemCount is checked " +
            "against the authoritative header count, and unsupported commands " +
            "accept no byte and terminate with UnsupportedConfig; a valid header " +
            "whose source extent requires 2^32 blocks terminates with " +
            "CapacityExceeded after header parsing because UInt32 " +
            "FrameResult.blockCount can report at most 2^32-1 completed blocks"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          bytes,
          frameData,
          "one exact scalar-byte BOL1 frame: nBytes is always one, frameStart is " +
            "asserted only on physical byte zero, frameEnd is asserted exactly on " +
            "the final physical byte, and a known command input count is exact; " +
            "the strict 20-byte header is followed by uninterrupted independently " +
            "validated raw, numeric, or mixed block records, with no block-local " +
            "resynchronization; an accepted malformed envelope beat is the terminal " +
            "observation and is included in result.inputItems; known-count end " +
            "and exhausted conditions are carried as registered one-bit witnesses " +
            "so the wide accounting count is outside the live byte-acceptance cone"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          reconstructed,
          frameData,
          "one binary32 stored-pattern sample per beat in source order with " +
            "nSamples equal to one and whole-frame markers rederived from the " +
            "validated header extent; each block is fully parsed and reconstructed " +
            "before any sample from that block is exposed, but successful earlier " +
            "blocks may already have transferred when a later block fails, so " +
            "consumers must treat the terminal result as the authoritative frame " +
            "commit; exact decoding of valid BOL1 bytes does not itself prove an " +
            "error bound against unavailable original samples"
        ),
        PortContract(
          "result",
          PortDirection.Output,
          result,
          frameResult,
          "exactly one stable backpressured FrameResult per accepted command: " +
            "frameId echoes the command, sourceId is moduleId, inputItems counts " +
            "accepted compressed bytes, outputItems(0) counts transferred samples, " +
            "outputBytes(0) is zero, and blockCount counts fully transferred blocks; " +
            "Success requires the declared source extent, final-byte marker, and any " +
            "known compressed-byte count to agree, while every child or envelope " +
            "failure resets both children before the next command is accepted"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(Binary32OddLatticeFrameCompressorContracts.identity),
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = parameters(maxBlockSize, moduleId),
      numericOperationPolicy = None
    )
  }

  /**
    * Internal parent-FSM contract used only to make the implementation graph
    * truthful.  It represents routing, tag derivation, validation, child reset,
    * and result aggregation implemented directly in the frame top; it is not an
    * independently exposed codec boundary.
    */
  def controller(
      maxBlockSize: Int = 64,
      moduleId: Int = 741
  ): ModuleContract = {
    checkedCapacity(maxBlockSize)
    checkedModuleId(moduleId)
    ModuleContract(
      identity = controllerIdentity,
      displayName = "BOL1 frame inverse routing and lifecycle controller",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract("cfg", PortDirection.Input, command, frameConfiguration,
          "public frame command retained until one terminal result"),
        PortContract("frame_in", PortDirection.Input, bytes, frameData,
          "public exact scalar-byte BOL1 stream subject to physical envelope checks " +
            "using registered start, end, and known-count-exhausted witnesses"),
        PortContract("frame_out", PortDirection.Output, reconstructed, frameData,
          "validated reconstructed samples gated to the public output"),
        PortContract("result", PortDirection.Output, result, frameResult,
          "authoritative joined frame completion after output, failure, or empty frame"),
        PortContract("header_in", PortDirection.Output, bytes, frameData,
          "only the first 20 accepted canonical frame bytes routed to the header parser"),
        PortContract(
          "header",
          PortDirection.Input,
          Binary32OddLatticeFrameHeaderContracts.header(maxBlockSize),
          frameMetadata,
          "fully validated header used to join source extent and derive every block command"
        ),
        PortContract("header_error", PortDirection.Input, streamStatus, frameStatus,
          "header diagnostic; a defensive simultaneous block diagnostic has " +
            "deterministic priority"),
        PortContract(
          "block_command",
          PortDirection.Output,
          Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.command(
            maxBlockSize),
          blockMetadata,
          "one full tag per serial block derived from command frameId, block index, " +
            "header block size and remaining source count, plus the header error bound"
        ),
        PortContract("block_in", PortDirection.Output, bytes, blockData,
          "post-header bytes routed uninterrupted to the currently commanded block inverse"),
        PortContract(
          "block_decision",
          PortDirection.Input,
          Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.decision(
            maxBlockSize),
          blockDecision,
          "one durable block result consumed before reconstructed replay is enabled"
        ),
        PortContract("block_reconstructed", PortDirection.Input, reconstructed, frameData,
          "atomic child block replay whose count and whole-frame markers are rechecked"),
        PortContract("block_error", PortDirection.Input, streamStatus, blockError,
          "block parse or reconstruction diagnostic with deterministic priority"),
        PortContract("block_busy", PortDirection.Input, busyFlag, blockBusy,
          "owner-release fence; the next block command waits until the inverse is idle")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.PipelineRecipe("binary32proof"),
      elaborationParameters = (parameters(maxBlockSize, moduleId) ++
        ElaborationParameterBinding.canonical(
          "controller-responsibility" ->
            "header-routing-tag-derivation-envelope-validation-error-join-child-reset"
        )).sortBy(_.name),
      numericOperationPolicy = None
    )
  }
}
