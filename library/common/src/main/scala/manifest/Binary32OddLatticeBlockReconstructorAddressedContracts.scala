/*
 * ReMoZ | manifest | Binary32OddLatticeBlockReconstructorAddressedContracts
 *
 * Native schema-1.7 contract for the checked addressed inverse of one BOL1 block.
 * - Methods: descriptor, readRequest, readResponse.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for the checked addressed inverse of one BOL1 block. */
object Binary32OddLatticeBlockReconstructorAddressedContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.binary32-odd-lattice-bol1-block-reconstructor-addressed"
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
  private val releaseOwnership = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val blockDecision = PortSemantics(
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
      "BOL1 addressed reconstruction capacity must be in [1, 64]"
    )
    maxBlockSize
  }

  def descriptor(maxBlockSize: Int): PayloadType.Record =
    Binary32OddLatticeBlockPayloadParserAddressedContracts.descriptor(
      checkedCapacity(maxBlockSize))

  def readRequest(maxBlockSize: Int): PayloadType.Record =
    Binary32OddLatticeBlockPayloadParserAddressedContracts.readRequest(
      checkedCapacity(maxBlockSize))

  def readResponse(maxBlockSize: Int): PayloadType.Record =
    Binary32OddLatticeBlockPayloadParserAddressedContracts.readResponse(
      checkedCapacity(maxBlockSize))

  def release(maxBlockSize: Int): PayloadType.Record =
    Binary32OddLatticeBlockPayloadParserAddressedContracts.release(
      checkedCapacity(maxBlockSize))

  def decision(maxBlockSize: Int): PayloadType.Record =
    Binary32OddLatticeCandidateReconstructorContracts.decision(
      checkedCapacity(maxBlockSize))

  val reconstructed: PayloadType.Scalar =
    Binary32OddLatticeCandidateReconstructorContracts.reconstructed

  def reconstructor(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Checked addressed binary32 odd-lattice BOL1 block reconstructor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 2),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "descriptor",
          PortDirection.Input,
          descriptor(maxBlockSize),
          blockMetadata,
          "one atomic parsed-block ownership outcome is captured completely on " +
            "acceptance; registered byte/count measurement, registered canonical " +
            "validation, and final dispatch occupy the following three cycles and " +
            "use only the retained descriptor, including its exact full " +
            "BlockTag, itemCount in [1,maxBlockSize], artifactAvailable/status " +
            "equivalence, mode, raw canonical-zero metadata and exact byte cost, or " +
            "numeric/mixed scale, positive odd step, canonical width, counts, and " +
            "strictly-smaller candidate byte cost; an unavailable canonical " +
            "descriptor is forwarded as one unavailable decision without reads or " +
            "release, while an available descriptor transfers one private artifact " +
            "owner that remains live through the exact-tag release"
        ),
        PortContract(
          "read",
          PortDirection.Output,
          readRequest(maxBlockSize),
          addressedRequest,
          "serial fully tagged requests cover every source position exactly once " +
            "from zero through descriptor.tag.itemCount-1; only one request is " +
            "outstanding, each request keeps the parsed owner fenced, and no request " +
            "is issued for an unavailable or rejected descriptor"
        ),
        PortContract(
          "read_out",
          PortDirection.Input,
          readResponse(maxBlockSize),
          addressedResponse,
          "every accepted response must match the exact full tag and requested " +
            "position; raw mode requires canonical-zero candidate fields and is " +
            "retained completely before publication, while numeric/mixed requires " +
            "canonical-zero rawBits, in-width codes, and canonical code/bypass field " +
            "exclusivity; final replay audits aggregate bypassCount and the maximum-" +
            "code-derived canonical bitWidth against the descriptor before success"
        ),
        PortContract(
          "release",
          PortDirection.Output,
          release(maxBlockSize),
          releaseOwnership,
          "exactly one full-tag release is held stable for every available parsed " +
            "artifact, and only after the final reconstructed sample transfers or " +
            "the terminal unavailable decision is accepted; unavailable input " +
            "descriptors own no artifact and produce no release"
        ),
        PortContract(
          "decision",
          PortDirection.Output,
          decision(maxBlockSize),
          blockDecision,
          "exactly one stable backpressured tagged decision per descriptor; success " +
            "and reconstructedAvailable are published only after descriptor checks, " +
            "all addressed responses, raw full-block buffering or checked candidate " +
            "reconstruction, and the aggregate replay audit succeed; rejection " +
            "publishes no sample, and accepting a successful decision is the sole " +
            "transition that permits reconstructed output"
        ),
        PortContract(
          "reconstructed",
          PortDirection.Output,
          reconstructed,
          frameData,
          "after an accepted successful decision, exactly descriptor.tag.itemCount " +
            "one-sample beats replay from position zero with markers rederived from " +
            "the retained full tag; raw words copy exactly, candidate bypass words " +
            "copy exactly, and numeric codes use checked base + code*step followed " +
            "by binary32 round-to-nearest-ties-to-even conversion; the block is " +
            "fully validated before any sample is exposed; this boundary consumes " +
            "an already parsed artifact, does not parse BOL1 bytes, and does not " +
            "prove an original-data error bound"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "one-shot diagnostic for noncanonical descriptor metadata, addressed " +
            "identity or field mismatch, aggregate replay mismatch, child protocol " +
            "failure, checked arithmetic failure, or malformed reconstructed " +
            "markers; failure never exposes an unvalidated partial block and an " +
            "owned parsed artifact is still released exactly once"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          blockStatus,
          "high while validating a descriptor, owning or replaying the parsed " +
            "artifact, retaining a raw block, driving checked candidate inverse " +
            "work, holding a decision or reconstructed beat, or waiting for the " +
            "exact full-tag release to transfer"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxBlockSize),
      inverse = None,
      reuseScope = ReuseScope.PipelineRecipe("binary32proof"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> ScalarFormat.binary32.canonicalName,
        "input-format-boundary" -> "binary32-odd-lattice-bol1",
        "internal-candidate-reconstructor" ->
          Binary32OddLatticeCandidateReconstructorContracts.identity.value,
        "max-block-size" -> maxBlockSize.toString,
        "ownership" -> "single-private-full-tag-addressed"
      ),
      numericOperationPolicy = None
    )
  }
}
