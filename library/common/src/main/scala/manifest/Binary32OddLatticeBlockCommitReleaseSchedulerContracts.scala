/*
 * ReMoZ | manifest | Binary32OddLatticeBlockCommitReleaseSchedulerContracts
 *
 * Native schema-1.7 contract for BOL1 block commit and dual-owner cleanup.
 * - Methods: serializeCommand, scheduler.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for BOL1 block commit and dual-owner cleanup. */
object Binary32OddLatticeBlockCommitReleaseSchedulerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-block-commit-release-scheduler"
  )

  val serializeCommandSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-block-serialize-command"
  val serializeOutcomeSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-block-serialize-outcome"
  val completionSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-block-commit-result"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")
  private val errorBoundPayload = PayloadType.Scalar(
    ScalarFormat.binary32,
    lanes = 1,
    envelope = ScalarEnvelope.BareCombinational
  )

  private val blockMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.Combinational,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val ownership = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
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
      "BOL1 commit/release scheduler capacity must be in [1, 64]"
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

  def serializeCommand(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      serializeCommandSchema,
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> "error-bound-bits-binary32",
      "field-01" -> "binary32-odd-lattice-bol1-block-selection-result",
      "selection-policy" -> "exact-strict-selector-token-preserved"
    )
  }

  val serializeOutcome: PayloadType.Record = record(
    serializeOutcomeSchema,
    "failure-rule" ->
      "non-success-committed-false-and-all-read-output-obligations-quiescent",
    "field-00" -> "committed-byte-count-uint64",
    "field-01" -> "committed-uint1",
    "field-02" -> "status-uint4",
    "field-03" -> "tag-last-block-uint1",
    "field-04" -> "tag-item-count-uint32",
    "field-05" -> "tag-block-index-uint32",
    "field-06" -> "tag-frame-id-uint16",
    "success-rule" ->
      "success-committed-true-exact-command-tag-and-selected-byte-count"
  )

  val completion: PayloadType.Record = record(
    completionSchema,
    "field-00" -> "candidate-owner-released-uint1",
    "field-01" -> "raw-owner-released-uint1",
    "field-02" -> "committed-byte-count-uint64",
    "field-03" -> "serialized-uint1",
    "field-04" -> "status-uint4",
    "field-05" -> "candidate-tag-last-block-uint1",
    "field-06" -> "candidate-tag-item-count-uint32",
    "field-07" -> "candidate-tag-block-index-uint32",
    "field-08" -> "candidate-tag-frame-id-uint16",
    "field-09" -> "raw-tag-last-block-uint1",
    "field-10" -> "raw-tag-item-count-uint32",
    "field-11" -> "raw-tag-block-index-uint32",
    "field-12" -> "raw-tag-frame-id-uint16",
    "publication-rule" ->
      "stable-after-every-advertised-live-owner-release"
  )

  def scheduler(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "BOL1 block commit and dual-owner release scheduler",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "decision",
          PortDirection.Input,
          Binary32OddLatticeBlockStrictSelectorContracts.result(maxBlockSize),
          blockMetadata,
          "one strict-selection token; a serializable token must carry matching " +
            "full tags, a supported live raw fallback, legal mode and exact " +
            "selected/raw costs; a terminal token bypasses serialization while " +
            "both independent tags and owner-live flags remain authoritative"
        ),
        PortContract(
          "error_bound_bits",
          PortDirection.Input,
          errorBoundPayload,
          blockConfiguration,
          "positive finite nonzero binary32 representation metadata sampled " +
            "atomically when decision transfers; the producer must hold it stable " +
            "for every cycle in which decision.valid is asserted"
        ),
        PortContract(
          "serializer_command",
          PortDirection.Output,
          serializeCommand(maxBlockSize),
          blockMetadata,
          "one stable command only for a canonical serializable decision, carrying " +
            "the unchanged selection token and exact sampled frame error bound; " +
            "terminal or locally malformed decisions produce no command"
        ),
        PortContract(
          "serializer_outcome",
          PortDirection.Input,
          serializeOutcome,
          blockMetadata,
          "one quiescent outcome per accepted command; Success requires committed, " +
            "the exact full command tag and selected byte count; non-Success " +
            "requires committed=false and promises that all accepted reads and " +
            "held outputs have drained before owner release"
        ),
        PortContract(
          "raw_release",
          PortDirection.Output,
          RawBlockArtifactStoreContracts.release(
            ScalarFormat.binary32,
            maxBlockSize
          ),
          ownership,
          "stable exact rawTag release iff rawOwnerLive, asserted only after a " +
            "successful commit, quiescent serializer failure, or durably handled " +
            "terminal decision"
        ),
        PortContract(
          "candidate_release",
          PortDirection.Output,
          Binary32OddLatticeCandidateArtifactStoreContracts.release(maxBlockSize),
          ownership,
          "stable exact candidateTag release iff candidateOwnerLive; independent " +
            "from raw release and retained until its own ready/valid transfer"
        ),
        PortContract(
          "completion",
          PortDirection.Output,
          completion,
          blockMetadata,
          "one stable authoritative result only after every advertised live owner " +
            "has released; Success is possible only after an exact serializer " +
            "commit, while terminal and serializer-failure statuses publish after " +
            "the same explicit cleanup"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "one-shot diagnostic when a terminal or malformed decision is handled, " +
            "or when a serializer outcome is failed or inconsistent; completion " +
            "remains the durable authoritative status"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          blockStatus,
          "high from decision reservation through command/outcome handling, every " +
            "required release, and any backpressured completion"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> ScalarFormat.binary32.canonicalName,
        "max-block-size" -> maxBlockSize.toString,
        "owner-count" -> "2",
        "release-policy" -> "parallel-independent-after-quiescent-outcome"
      ),
      numericOperationPolicy = None
    )
  }
}
