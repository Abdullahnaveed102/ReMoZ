/*
 * ReMoZ | manifest | Binary32OddLatticeBlockScheduledSerializerAddressedContracts
 *
 * Native schema-1.7 contract for the complete addressed BOL1 block serialization
 * transaction boundary.
 * - Method: serializer.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.7 contract for the complete addressed BOL1 block
  * serialization transaction boundary.
  *
  * This boundary composes the commit/release scheduler with the addressed
  * payload serializer. The scheduler remains the sole public diagnostic
  * authority, so one serializer failure cannot appear as two public pulses.
  */
object Binary32OddLatticeBlockScheduledSerializerAddressedContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-block-scheduled-serializer-addressed"
  )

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
  private val addressedRequest = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed,
    OrderingSemantics.ExplicitAddress
  )
  private val addressedResponse = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed,
    OrderingSemantics.InOrder
  )
  private val blockBytes = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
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
      "BOL1 scheduled serializer capacity must be in [1, 64]"
    )
    maxBlockSize
  }

  def serializer(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Scheduled addressed binary32 odd-lattice BOL1 block serializer",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "decision",
          PortDirection.Input,
          Binary32OddLatticeBlockStrictSelectorContracts.result(maxBlockSize),
          blockMetadata,
          "one strict-selection token; serializable decisions must retain matching " +
            "full raw/candidate tags, canonical live-owner state, legal mode, and " +
            "exact selected/raw costs, while terminal decisions bypass byte " +
            "serialization but still perform every advertised owner release"
        ),
        PortContract(
          "error_bound_bits",
          PortDirection.Input,
          errorBoundPayload,
          blockConfiguration,
          "positive finite nonzero binary32 representation metadata sampled " +
            "atomically with decision; its producer must hold it stable whenever " +
            "decision.valid is asserted, including while decision is backpressured"
        ),
        PortContract(
          "raw_read",
          PortDirection.Output,
          RawBlockArtifactStoreContracts.readRequest(
            ScalarFormat.binary32,
            maxBlockSize
          ),
          addressedRequest,
          "fully tagged source-position requests forwarded unchanged from the " +
            "payload serializer only for a selected raw block"
        ),
        PortContract(
          "raw_read_out",
          PortDirection.Input,
          RawBlockArtifactStoreContracts.readResponse(
            ScalarFormat.binary32,
            maxBlockSize
          ),
          addressedResponse,
          "one exact binary32 stored-pattern response for each accepted raw request; " +
            "full tag and position are checked before little-endian byte emission"
        ),
        PortContract(
          "candidate_read",
          PortDirection.Output,
          Binary32OddLatticeCandidateArtifactStoreContracts.readRequest(
            maxBlockSize),
          addressedRequest,
          "fully tagged candidate-position requests forwarded unchanged for " +
            "candidate audit, numeric-code replay, and ordered mixed bypass replay"
        ),
        PortContract(
          "candidate_read_out",
          PortDirection.Input,
          Binary32OddLatticeCandidateArtifactStoreContracts.readResponse(
            maxBlockSize),
          addressedResponse,
          "one retained candidate response per request; full tag, position, " +
            "canonical numeric-or-bypass fields, width, and audit counts are " +
            "validated before any dependent byte is committed"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          Binary32OddLatticeFrameHeaderContracts.bytes,
          blockBytes,
          "exact scalar BOL1 block bytes with nBytes=1 and frameStart=false: raw, " +
            "numeric, and mixed layouts are emitted in canonical order, every " +
            "presented beat is stable under backpressure, and frameEnd occurs only " +
            "on the final byte of a selected last block"
        ),
        PortContract(
          "raw_release",
          PortDirection.Output,
          RawBlockArtifactStoreContracts.release(
            ScalarFormat.binary32,
            maxBlockSize
          ),
          ownership,
          "stable exact rawTag release iff rawOwnerLive, never before a successful " +
            "final-byte commit or a quiescent serializer/terminal failure; retained " +
            "independently until its own ready/valid transfer"
        ),
        PortContract(
          "candidate_release",
          PortDirection.Output,
          Binary32OddLatticeCandidateArtifactStoreContracts.release(maxBlockSize),
          ownership,
          "stable exact candidateTag release iff candidateOwnerLive, never before " +
            "successful final-byte commit or quiescent failure and independent of " +
            "raw-release backpressure"
        ),
        PortContract(
          "completion",
          PortDirection.Output,
          Binary32OddLatticeBlockCommitReleaseSchedulerContracts.completion,
          blockMetadata,
          "one stable authoritative result only after every advertised live owner " +
            "release transfers; serialized Success carries the two exact owner " +
            "tags and exact selected byte count, while terminal or serializer " +
            "failure publishes the same explicit cleanup record without commit"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "one scheduler-authoritative diagnostic pulse per rejected decision, " +
            "terminal status, or serializer failure; the serializer's immediate " +
            "diagnostic is deliberately not re-emitted, and completion is the " +
            "durable authoritative status"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          blockStatus,
          "high while either internal child owns the transaction: command " +
            "validation, bound decoding, addressed reads, byte emission, quiescent " +
            "outcome handling, independent releases, or backpressured completion"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "diagnostic-authority" ->
          Binary32OddLatticeBlockCommitReleaseSchedulerContracts.identity.value,
        "format" -> ScalarFormat.binary32.canonicalName,
        "internal-composition" ->
          "commit-release-scheduler-plus-addressed-payload-serializer",
        "internal-payload-serializer" ->
          Binary32OddLatticeBlockPayloadSerializerAddressedContracts.identity.value,
        "internal-scheduler" ->
          Binary32OddLatticeBlockCommitReleaseSchedulerContracts.identity.value,
        "max-block-size" -> maxBlockSize.toString,
        "output-bytes-per-beat" -> "1",
        "release-policy" ->
          "parallel-independent-after-final-byte-or-quiescent-failure",
        "storage-access" -> "fully-tagged-one-outstanding-addressed"
      ),
      numericOperationPolicy = None
    )
  }
}
