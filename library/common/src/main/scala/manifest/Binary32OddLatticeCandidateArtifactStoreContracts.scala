/*
 * ReMoZ | manifest | Binary32OddLatticeCandidateArtifactStoreContracts
 *
 * Native schema-1.7 contract for the durable odd-lattice candidate owner.
 * - Methods: proofDecision, candidate, descriptor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for the durable odd-lattice candidate owner. */
object Binary32OddLatticeCandidateArtifactStoreContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.binary32-odd-lattice-candidate-artifact-store-addressed"
  )

  val descriptorSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-candidate-artifact-descriptor"
  val readRequestSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-candidate-artifact-read-request"
  val readResponseSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-candidate-artifact-read-response"
  val releaseSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-candidate-artifact-release"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 4096,
      "binary32 odd-lattice candidate capacity must be in [1, 4096]"
    )
    maxBlockSize
  }

  private def addressBits(maxBlockSize: Int): Int =
    math.max(1, Integer.SIZE - Integer.numberOfLeadingZeros(maxBlockSize - 1))

  private def countBits(maxBlockSize: Int): Int =
    Integer.SIZE - Integer.numberOfLeadingZeros(maxBlockSize)

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  def proofDecision(maxBlockSize: Int): PayloadType.Record =
    Binary32OddLatticeProofBlockContracts.decision(
      checkedCapacity(maxBlockSize)
    )

  def candidate(maxBlockSize: Int): PayloadType.FramedNumericRecord =
    Binary32OddLatticeProofBlockContracts.candidate(
      checkedCapacity(maxBlockSize)
    )

  def descriptor(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      descriptorSchema,
      "block-capacity" -> maxBlockSize.toString,
      "bypass-count-bits" -> countBits(maxBlockSize).toString,
      "candidate-only-fields-on-unavailable" -> "canonical-zero",
      "field-00" -> s"bypass-count-uint${countBits(maxBlockSize)}",
      "field-01" -> "bit-width-uint7",
      "field-02" -> "step-uint64",
      "field-03" -> "base-sint64",
      "field-04" -> "scale-sint9",
      "field-05" -> "selection-status-uint4",
      "field-06" -> "candidate-available-uint1",
      "field-07" -> "tag-last-block-uint1",
      "field-08" -> "tag-item-count-uint32",
      "field-09" -> "tag-block-index-uint32",
      "field-10" -> "tag-frame-id-uint16",
      "ownership" -> "readable-after-descriptor-until-exact-full-tag-release"
    )
  }

  def readRequest(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      readRequestSchema,
      "address-bits" -> addressBits(maxBlockSize).toString,
      "address-kind" -> "candidate-position",
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> s"position-uint${addressBits(maxBlockSize)}",
      "field-01" -> "tag-last-block-uint1",
      "field-02" -> "tag-item-count-uint32",
      "field-03" -> "tag-block-index-uint32",
      "field-04" -> "tag-frame-id-uint16",
      "identity" -> "exact-full-block-tag"
    )
  }

  def readResponse(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      readResponseSchema,
      "address-bits" -> addressBits(maxBlockSize).toString,
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> "bypass-uint1",
      "field-01" -> "bypass-bits-binary32",
      "field-02" -> "code-uint64",
      "field-03" -> s"position-uint${addressBits(maxBlockSize)}",
      "field-04" -> "tag-last-block-uint1",
      "field-05" -> "tag-item-count-uint32",
      "field-06" -> "tag-block-index-uint32",
      "field-07" -> "tag-frame-id-uint16",
      "response-order" -> "one-outstanding-request-in-order"
    )
  }

  def release(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      releaseSchema,
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> "tag-last-block-uint1",
      "field-01" -> "tag-item-count-uint32",
      "field-02" -> "tag-block-index-uint32",
      "field-03" -> "tag-frame-id-uint16",
      "ownership-rule" -> "exact-full-block-tag-after-read-drain"
    )
  }

  private val blockStatus = PortSemantics(
    PortRole.Status,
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
  private val combinationalStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.Combinational,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  def store(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Addressed binary32 odd-lattice candidate artifact store",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          "decision",
          PortDirection.Input,
          proofDecision(maxBlockSize),
          blockStatus,
          "one proof-block outcome; itemCount must be in [1,maxBlockSize], " +
            "candidateAvailable must equal Success, successful scale must lie " +
            "in [-149,127], and successful step must be positive and odd; an " +
            "unavailable proof outcome publishes one non-owning descriptor and " +
            "consumes no candidate beat; a decision violating those input " +
            "requirements is likewise a terminal non-owning outcome, and a " +
            "compliant producer must not issue candidate data after that reject"
        ),
        PortContract(
          "candidate_in",
          PortDirection.Input,
          candidate(maxBlockSize),
          frameData,
          "exactly decision.tag.itemCount one-sample beats after a successful " +
            "decision; markers and canonical numeric/bypass fields are validated " +
            "over the complete commanded extent; final-sample aggregates pass " +
            "through one registered finalization cycle before descriptor " +
            "publication, no descriptor or readable entry is exposed early, " +
            "and all-bypass metadata must be exactly " +
            "scale=0, base=0, step=1 with derived bitWidth=0"
        ),
        PortContract(
          "descriptor",
          PortDirection.Output,
          descriptor(maxBlockSize),
          blockMetadata,
          "one stable atomic outcome per accepted decision; successful outcomes " +
            "publish the exact full tag, retained proof metadata, canonical " +
            "maximum-code bit width, and bypass count only after every candidate " +
            "beat validates; rejected outcomes carry candidateAvailable=false " +
            "with canonical-zero candidate-only fields and own no readable store"
        ),
        PortContract(
          "read",
          PortDirection.Input,
          readRequest(maxBlockSize),
          addressedRequest,
          "one request may be outstanding after a successful descriptor transfer; " +
            "the exact full block tag and an in-range position are mandatory, an " +
            "asserted request fences release, and an invalid request is consumed " +
            "with ProtocolViolation while preserving the artifact"
        ),
        PortContract(
          "read_out",
          PortDirection.Output,
          readResponse(maxBlockSize),
          addressedResponse,
          "the exact retained format-neutral candidate position and full block " +
            "tag for the accepted request; code, bypass bits, bypass flag, tag, " +
            "and position remain stable under backpressure"
        ),
        PortContract(
          "release",
          PortDirection.Input,
          release(maxBlockSize),
          ownership,
          "accepted only after descriptor transfer when no request is asserted " +
            "and no memory read or response is pending; an exact full-tag match " +
            "frees the owner, while a wrong tag is consumed with " +
            "ProtocolViolation and preserves the live artifact"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "one-cycle unbackpressured status for invalid source metadata, malformed " +
            "candidate completion, invalid addressed access, or wrong release; " +
            "live read/release errors never destroy retained state"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          combinationalStatus,
          "high while capturing, finalizing, publishing, retaining, reading, or " +
            "holding an addressed response; low only when another proof decision " +
            "may start"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.PipelineRecipe("binary32proof"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "candidate-code-format" -> ScalarFormat.UInt(64).canonicalName,
        "format" -> ScalarFormat.binary32.canonicalName,
        "max-block-size" -> maxBlockSize.toString,
        "storage" -> "sync-read-memory"
      ),
      numericOperationPolicy = None
    )
  }
}
