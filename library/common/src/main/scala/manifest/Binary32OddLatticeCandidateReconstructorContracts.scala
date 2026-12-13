/*
 * ReMoZ | manifest | Binary32OddLatticeCandidateReconstructorContracts
 *
 * Native schema-1.7 contract for the 64-sample binary32 odd-lattice candidate
 * reconstructor.
 * - Methods: descriptor, candidate, decision.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.7 contract for the 64-sample binary32 odd-lattice
  * candidate reconstructor.
  *
  * This block-atomic pipeline slice consumes a previously proved format-neutral
  * odd-lattice candidate artifact, reconstructs the exact stored bits
  * prescribed by the retained base/step/scale descriptor, and exposes no
  * output sample until the complete commanded extent has been accepted and
  * validated.
  */
object Binary32OddLatticeCandidateReconstructorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.binary32-odd-lattice-candidate-reconstructor"
  )

  val decisionSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-reconstruction-decision"
  val streamStatusBits: Int = 4

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 4096,
      "binary32 odd-lattice reconstructor capacity must be in [1, 4096]"
    )
    maxBlockSize
  }

  private def parameters(
      maxBlockSize: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "candidate-code-format" -> ScalarFormat.UInt(64).canonicalName,
      "format" -> ScalarFormat.binary32.canonicalName,
      "max-block-size" -> checkedCapacity(maxBlockSize).toString
    )

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record =
    PayloadType.Record(
      schema,
      bindings.toVector.sortBy(_._1).map { case (name, value) =>
        RecordParameterBinding(name, value)
      }
    )

  def descriptor(maxBlockSize: Int): PayloadType.Record =
    Binary32OddLatticeProofBlockContracts.decision(maxBlockSize)

  def candidate(maxBlockSize: Int): PayloadType.FramedNumericRecord =
    Binary32OddLatticeProofBlockContracts.candidate(maxBlockSize)

  def decision(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      decisionSchema,
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> s"reconstruction-status-uint$streamStatusBits",
      "field-01" -> "reconstructed-available-uint1",
      "field-02" -> "tag-last-block-uint1",
      "field-03" -> "tag-item-count-uint32",
      "field-04" -> "tag-block-index-uint32",
      "field-05" -> "tag-frame-id-uint16",
      "status-domain" ->
        "success-unsupportedconfig-protocolviolation-arithmeticoverflow-capacityexceeded-malformedstream-errorboundviolation-internalerror"
    )
  }

  def reconstructed: PayloadType.Scalar =
    PayloadType.Scalar(
      ScalarFormat.binary32,
      lanes = 1,
      envelope = ScalarEnvelope.FramedSampleBeat
    )

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val blockStatus = PortSemantics(
    PortRole.Status,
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

  def reconstructor(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Binary32 odd-lattice proved-candidate reconstructor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "descriptor",
          PortDirection.Input,
          descriptor(maxBlockSize),
          blockStatus,
          "one tagged proof-block decision per block; itemCount must lie in " +
            "[1,maxBlockSize], candidate_available must equal Success on a " +
            "successful descriptor, unsupported scale becomes UnsupportedConfig, " +
            "and unavailable upstream outcomes are forwarded without consuming " +
            "candidate beats; inconsistent candidate_available versus status is " +
            "InternalError; descriptor rejection never leaks a reconstructed " +
            "sample or consumes candidate input; this descriptor is the upstream " +
            "proof-block status artifact, not a parent-owned configuration record"
        ),
        PortContract(
          "candidate",
          PortDirection.Input,
          candidate(maxBlockSize),
          frameData,
          "exactly descriptor.tag.itemCount one-sample candidate beats; every " +
            "beat must carry nSamples=1 and canonical block-derived markers; " +
            "numeric positions carry a UInt64 odd-lattice code with canonical-zero " +
            "bypass_bits, exact-bypass positions carry one non-finite-normal " +
            "binary32 stored pattern with canonical-zero code, and any malformed " +
            "field or marker is drained before one final reject decision; every " +
            "numeric block requires a positive odd step, while an all-bypass " +
            "success requires the unique canonical descriptor scale=0, base=0, " +
            "step=1; numeric positions must pass the exact early-terminating " +
            "checked product plus RNE reconstruction"
        ),
        PortContract(
          "decision",
          PortDirection.Output,
          decision(maxBlockSize),
          blockDecision,
          "exactly one stable backpressured tagged block decision per accepted " +
            "descriptor; reconstructed_available is true only when every candidate " +
            "position has been accepted, numeric positions have passed the exact " +
            "early-terminating checked product and binary32 round-to-nearest-" +
            "ties-to-even reconstruction, " +
            "and the complete reconstructed block has been buffered without any " +
            "protocol, malformed-stream, arithmetic-overflow, or upstream-status " +
            "failure; on every reject the module drains the commanded extent, " +
            "emits one unavailable decision, and leaks no partial output block"
        ),
        PortContract(
          "reconstructed",
          PortDirection.Output,
          reconstructed,
          frameData,
          "no reconstructed SampleBeat becomes visible unless the decision " +
            "succeeds and is accepted; then exactly descriptor.tag.itemCount " +
            "one-sample beats replay from position zero in order with frameStart " +
            "and frameEnd rederived from the retained tag; numeric positions emit " +
            "the exact IEEE binary32 stored bits prescribed by base + code*step " +
            "followed by checked binary32 RNE conversion and must be finite normal, " +
            "while bypass positions copy their exact stored word unchanged; this is " +
            "a stored-pattern sample stream, not a byte format, not a complete " +
            "codec, and not a claim about original-data error bounds, compression " +
            "ratio, or throughput"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxBlockSize),
      inverse = None,
      reuseScope = ReuseScope.PipelineRecipe("binary32proof"),
      elaborationParameters = parameters(maxBlockSize),
      numericOperationPolicy = None
    )
  }
}
