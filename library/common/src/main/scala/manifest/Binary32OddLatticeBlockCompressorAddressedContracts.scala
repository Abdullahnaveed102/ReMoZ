/*
 * ReMoZ | manifest | Binary32OddLatticeBlockCompressorAddressedContracts
 *
 * Native schema-1.7 contract for the connected BOL1 forward block service.
 * - Methods: command, input, compressor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for the connected BOL1 forward block service. */
object Binary32OddLatticeBlockCompressorAddressedContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-block-compressor-addressed"
  )

  val commandSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-block-compression-command"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private val blockConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val blockBytes = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockMetadata = PortSemantics(
    PortRole.Metadata,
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
  private val blockStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.Combinational,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 64,
      "BOL1 addressed block compressor capacity must be in [1, 64]"
    )
    maxBlockSize
  }

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  def command(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      commandSchema,
      "block-capacity" -> maxBlockSize.toString,
      "error-bound-domain" -> "positive-finite-nonzero-binary32-stored-pattern",
      "field-00" -> "error-bound-bits-binary32",
      "field-01" -> "tag-last-block-uint1",
      "field-02" -> "tag-item-count-uint32",
      "field-03" -> "tag-block-index-uint32",
      "field-04" -> "tag-frame-id-uint16",
      "item-count-range" -> "one-to-max-block-size",
      "transaction-extent" -> "authoritative-command-item-count"
    )
  }

  def input(maxBlockSize: Int): PayloadType.Scalar =
    RawBlockArtifactStoreContracts.scalarInput(
      ScalarFormat.binary32,
      checkedCapacity(maxBlockSize)
    )

  val bytes: PayloadType.Bytes =
    Binary32OddLatticeFrameHeaderContracts.bytes

  val completion: PayloadType.Record =
    Binary32OddLatticeBlockCommitReleaseSchedulerContracts.completion

  def compressor(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName =
        "Connected addressed binary32 odd-lattice BOL1 block compressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "command",
          PortDirection.Input,
          command(maxBlockSize),
          blockConfiguration,
          "one authoritative full BlockTag and one positive finite nonzero " +
            "binary32 error-bound stored pattern for an independently delimited " +
            "block; itemCount must be in [1,maxBlockSize] and defines the exact " +
            "transaction extent, while frameId, blockIndex, and lastBlock are " +
            "retained through selection, serialization, release, and completion"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          input(maxBlockSize),
          frameData,
          "exactly command.tag.itemCount scalar SampleBeat(1,32) transfers; " +
            "nSamples must equal one on every beat, frameStart is true exactly " +
            "at position zero when blockIndex is zero, and frameEnd is true " +
            "exactly at the final position when lastBlock is true; capture is " +
            "command-counted rather than marker-terminated, so a malformed " +
            "marker is retired only after the complete commanded extent, and a " +
            "truncated producer that stops early cannot be cleaned up locally " +
            "because this service has no abort input—the parent must guarantee " +
            "all itemCount transfers or reset/abort the enclosing transaction"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          bytes,
          blockBytes,
          "only for a successful strict selection, the complete canonical BOL1 " +
            "raw, numeric, or mixed block record as one byte per beat; nBytes " +
            "equals one, frameStart is always false, frameEnd is true only on " +
            "the final byte of a selected last block, raw wins every exact-cost " +
            "tie or candidate failure, and every presented byte remains stable " +
            "under backpressure; no common 20-byte frame header is emitted"
        ),
        PortContract(
          "completion",
          PortDirection.Output,
          completion,
          blockMetadata,
          "one stable authoritative tagged result after serialization is " +
            "quiescent and every advertised raw or candidate owner has accepted " +
            "its independent exact-full-tag release; serialized Success carries " +
            "the exact committed block-byte count and release flags, while an " +
            "invalid command, malformed full input extent, terminal selection, " +
            "or serializer failure carries no committed bytes and still proves " +
            "that every live owner advertised by the result was released"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "at most one first-observed child diagnostic pulse per active command " +
            "from raw/candidate ownership, exact cost, strict selection, or the " +
            "scheduled serializer; candidate-local construction failure may be " +
            "a clean raw fallback with no pulse, and the backpressured completion " +
            "rather than this transient diagnostic is the durable commit result"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          blockStatus,
          "high from command reservation through dual capture, exact scaling, " +
            "candidate construction and proof, addressed selection/serialization " +
            "work, all required owner releases, and any backpressured completion"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound(
        "command.error_bound_bits for every successfully serialized numeric position; raw and bypass positions preserve exact stored bits"
      ),
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> ScalarFormat.binary32.canonicalName,
        "input-lanes" -> "1",
        "input-nsamples" -> "exactly-one",
        "internal-candidate-store" ->
          Binary32OddLatticeCandidateArtifactStoreContracts.identity.value,
        "internal-cost" ->
          Binary32OddLatticeBlockCostContracts.identity.value,
        "internal-dyadic" ->
          FramedBinary32DyadicContracts.encoderIdentity.value,
        "internal-proof" ->
          Binary32OddLatticeProofBlockContracts.identity.value,
        "internal-raw-store" ->
          RawBlockArtifactStoreContracts.identity.value,
        "internal-scaler" ->
          FramedBinary32BlockScaledInt64Contracts.scalerIdentity.value,
        "internal-scheduled-serializer" ->
          Binary32OddLatticeBlockScheduledSerializerAddressedContracts.identity.value,
        "internal-selector" ->
          Binary32OddLatticeBlockStrictSelectorContracts.identity.value,
        "internal-splitter" ->
          FramedFloatingDomainBoundaryContracts.splitterIdentity.value,
        "max-block-size" -> maxBlockSize.toString,
        "output-bytes-per-beat" -> "1",
        "raw-read-arbitration" ->
          "proof-priority-one-outstanding-with-retained-response-owner",
        "service-scope" -> "one-bol1-block-not-complete-frame-codec",
        "source-fork" -> "atomic-raw-store-and-floating-domain-dual-accept",
        "transaction-termination" -> "authoritative-command-item-count",
        "truncation-policy" -> "parent-must-deliver-full-count-no-local-abort"
      ),
      // This composite contains exact representation/storage stages, checked
      // lossy quantization/proof, and exact byte formatting. A single primitive
      // numeric-operation policy would erase those distinct responsibilities.
      numericOperationPolicy = None
    )
  }
}
