/*
 * ReMoZ | manifest | Binary32OddLatticeBlockPayloadSerializerAddressedContracts
 *
 * Native schema-1.7 contract for the addressed BOL1 block-byte serializer.
 * - Method: serializer.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for the addressed BOL1 block-byte serializer. */
object Binary32OddLatticeBlockPayloadSerializerAddressedContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-block-payload-serializer-addressed"
  )

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private val blockMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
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
      "BOL1 payload serializer capacity must be in [1, 64]"
    )
    maxBlockSize
  }

  def serializer(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Addressed binary32 odd-lattice BOL1 block payload serializer",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "command",
          PortDirection.Input,
          Binary32OddLatticeBlockCommitReleaseSchedulerContracts
            .serializeCommand(maxBlockSize),
          blockMetadata,
          "one complete strict-selection token plus the frame's positive finite " +
            "nonzero binary32 error-bound bits; the selected block must have " +
            "matching full raw/candidate tags, a supported live raw owner, a " +
            "legal raw/numeric/mixed mode, exact raw and selected byte counts, " +
            "and a successful live candidate owner whose exact candidate bytes " +
            "are strictly fewer than raw for candidate modes; malformed " +
            "commands emit no byte and publish a non-committed quiescent outcome"
        ),
        PortContract(
          "raw_read",
          PortDirection.Output,
          RawBlockArtifactStoreContracts.readRequest(
            ScalarFormat.binary32,
            maxBlockSize
          ),
          addressedRequest,
          "one fully tagged source-position request at a time in raw mode; every " +
            "position from zero through itemCount-1 is requested in source order " +
            "only after the two-byte raw prefix is accepted"
        ),
        PortContract(
          "raw_read_out",
          PortDirection.Input,
          RawBlockArtifactStoreContracts.readResponse(
            ScalarFormat.binary32,
            maxBlockSize
          ),
          addressedResponse,
          "one exact binary32 stored-pattern response per accepted raw request; " +
            "all four tag fields and position must match before its u32 little-" +
            "endian bytes are exposed, and a rejected response is consumed before " +
            "the quiescent failure outcome"
        ),
        PortContract(
          "candidate_read",
          PortDirection.Output,
          Binary32OddLatticeCandidateArtifactStoreContracts.readRequest(
            maxBlockSize),
          addressedRequest,
          "one fully tagged candidate-position request at a time; candidate modes " +
            "first audit every retained position to prove bypass/numeric counts and " +
            "maximum-code width, then replay positions for numeric-code packing and, " +
            "in mixed mode, ordered bypass-side emission"
        ),
        PortContract(
          "candidate_read_out",
          PortDirection.Input,
          Binary32OddLatticeCandidateArtifactStoreContracts.readResponse(
            maxBlockSize),
          addressedResponse,
          "one retained code/bypass response per request; exact full tag, position, " +
            "canonical numeric-or-bypass fields, advertised bit width, and audit " +
            "counts are checked before use; every accepted response obligation is " +
            "consumed or drained before a failure outcome"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          Binary32OddLatticeFrameHeaderContracts.bytes,
          blockBytes,
          "exact scalar BOL1 block bytes with nBytes=1 and frameStart=false: raw " +
            "is mode/count followed by source-order u32 little-endian words; " +
            "numeric/mixed is mode/count/bitWidth/scale-s16le/base-s64le, optional " +
            "LSB-position-first bitmap, source-order numeric codes packed LSB-first " +
            "and byte-rounded once with canonical-zero high padding, then mixed " +
            "bypass u32 little-endian words; frameEnd is asserted only on the final " +
            "byte of a last block, and every presented byte remains stable while " +
            "backpressured"
        ),
        PortContract(
          "outcome",
          PortDirection.Output,
          Binary32OddLatticeBlockCommitReleaseSchedulerContracts.serializeOutcome,
          blockMetadata,
          "one stable quiescent result per accepted command; Success, committed=true, " +
            "the exact command tag, and selectedBlockByteCount are published only " +
            "after the final selected byte transfers; any command, decoded-bound, " +
            "derived-step, audit, addressed-response, or byte-count violation emits " +
            "a non-Success committed=false result with whole-block committed count " +
            "zero only after child/read/output obligations are quiescent; a failure " +
            "after prefix emission may have transferred partial block bytes, so the " +
            "frame parent must abort rather than continue that BOL1 frame"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "one-shot diagnostic accompanying each rejected command or runtime " +
            "serialization failure; the backpressured outcome is the durable " +
            "authoritative status and a subsequent command waits until it transfers"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          blockStatus,
          "high while decoding or re-deriving the bound, auditing/replaying either " +
            "owner, emitting any prefix/bitmap/code/raw/bypass byte, or retaining a " +
            "backpressured quiescent outcome"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> ScalarFormat.binary32.canonicalName,
        "internal-code-packer" -> LsbReservoirContracts.writerIdentity.value,
        "internal-code-packer-max-field-bits" -> "64",
        "internal-code-packer-word-bits" -> "8",
        "internal-error-bound-decoder" ->
          PositiveBinary32ErrorBoundDecoderContracts.identity.value,
        "internal-radius-deriver" ->
          Binary32OddLatticeRadiusDeriverContracts.identity.value,
        "max-block-size" -> maxBlockSize.toString,
        "output-bytes-per-beat" -> "1",
        "storage-access" -> "fully-tagged-one-outstanding-addressed"
      ),
      numericOperationPolicy = None
    )
  }
}
