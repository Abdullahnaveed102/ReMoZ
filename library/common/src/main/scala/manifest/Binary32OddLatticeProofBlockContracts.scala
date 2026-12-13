/*
 * ReMoZ | manifest | Binary32OddLatticeProofBlockContracts
 *
 * Native schema-1.7 contract for the 64-sample binary32 odd-lattice proof block.
 * - Methods: command, scaledInput, rawReadRequest.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.7 contract for the 64-sample binary32 odd-lattice proof
  * block.
  *
  * This module is a block-atomic bounded-lossy pipeline slice, not a generic
  * primitive. It starts from a previously accepted exact scaled-int64 block,
  * derives one minimum-based odd lattice, proves every numeric candidate
  * position against the parent-owned raw binary32 artifact, and publishes a
  * format-neutral candidate stream only when the complete block succeeds.
  */
object Binary32OddLatticeProofBlockContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.binary32-odd-lattice-proof-block"
  )

  val commandSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-proof-command"
  val decisionSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-proof-decision"
  val candidateSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-proof-candidate"

  val streamStatusBits: Int = 4

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 4096,
      "binary32 odd-lattice proof block capacity must be in [1, 4096]"
    )
    maxBlockSize
  }

  private def parameters(
      maxBlockSize: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "candidate-code-format" -> ScalarFormat.UInt(64).canonicalName,
      "format" -> ScalarFormat.binary32.canonicalName,
      "max-block-size" -> checkedCapacity(maxBlockSize).toString,
      "scaled-format" -> ScalarFormat.SInt(64).canonicalName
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

  def command(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      commandSchema,
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> "error-bound-bits-binary32",
      "field-01" -> "scale-sint9",
      "field-02" -> s"selection-status-uint$streamStatusBits",
      "field-03" -> "candidate-available-uint1",
      "field-04" -> "tag-last-block-uint1",
      "field-05" -> "tag-item-count-uint32",
      "field-06" -> "tag-block-index-uint32",
      "field-07" -> "tag-frame-id-uint16",
      "item-count-range" -> "one-to-max-block-size",
      "source-decision-schema" -> "binary32-block-scale-decision"
    )
  }

  def scaledInput(maxBlockSize: Int): PayloadType.FramedNumericRecord =
    FramedBinary32BlockScaledInt64Contracts.scaledRecord(maxBlockSize)

  def rawReadRequest(maxBlockSize: Int): PayloadType.Record =
    RawBlockArtifactStoreContracts.readRequest(
      ScalarFormat.binary32, checkedCapacity(maxBlockSize)
    )

  def rawReadResponse(maxBlockSize: Int): PayloadType.Record =
    RawBlockArtifactStoreContracts.readResponse(
      ScalarFormat.binary32, checkedCapacity(maxBlockSize)
    )

  def decision(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      decisionSchema,
      "block-capacity" -> maxBlockSize.toString,
      "candidate-scale-base-step-on-reject" -> "canonical-zero",
      "field-00" -> "step-uint64",
      "field-01" -> "base-sint64",
      "field-02" -> "scale-sint9",
      "field-03" -> s"selection-status-uint$streamStatusBits",
      "field-04" -> "candidate-available-uint1",
      "field-05" -> "tag-last-block-uint1",
      "field-06" -> "tag-item-count-uint32",
      "field-07" -> "tag-block-index-uint32",
      "field-08" -> "tag-frame-id-uint16",
      "raw-owner" -> "parent-pipeline",
      "status-domain" ->
        "success-unsupportedconfig-protocolviolation-arithmeticoverflow-capacityexceeded-malformedstream-errorboundviolation-internalerror"
    )
  }

  def candidate(maxBlockSize: Int): PayloadType.FramedNumericRecord = {
    checkedCapacity(maxBlockSize)
    PayloadType.FramedNumericRecord(
      candidateSchema,
      Vector(
        NumericRecordField("code", ScalarFormat.UInt(64)),
        NumericRecordField("bypass_bits", ScalarFormat.binary32),
        NumericRecordField("bypass", ScalarFormat.UInt(1))
      ),
      lanes = 1,
      parameters = Vector(
        RecordParameterBinding("block-capacity", maxBlockSize.toString),
        RecordParameterBinding("candidate-domain", "format-neutral-proof-gated"),
        RecordParameterBinding("numeric-code-domain", "unsigned-odd-lattice-index"),
        RecordParameterBinding("raw-fallback-owner", "parent-pipeline")
      )
    )
  }

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val blockConfig = PortSemantics(
    PortRole.Configuration,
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
  private val blockDecision = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  def block(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Binary32 odd-lattice proof-gated block candidate builder",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "command",
          PortDirection.Input,
          command(maxBlockSize),
          blockConfig,
          "one authoritative source-scale decision plus one positive binary32 " +
            "error bound per block; itemCount must lie in [1,maxBlockSize], " +
            "candidateAvailable must equal Success on the incoming source " +
            "decision, and supported scales are [-149,127]; a rejected source " +
            "decision is forwarded without consuming scaled beats, inconsistent " +
            "source availability/status is InternalError, and unsupported " +
            "itemCount or scale becomes UnsupportedConfig; otherwise the block " +
            "captures the command, decodes E, derives radius and step, and then " +
            "drains exactly tag.itemCount scaled beats before publishing any " +
            "decision"
        ),
        PortContract(
          "scaled_in",
          PortDirection.Input,
          scaledInput(maxBlockSize),
          frameData,
          "exactly command.tag.itemCount one-sample beats from the successful " +
            "checked binary32 scaled-int64 boundary; every beat must carry " +
            "nSamples=1 and canonical block-derived frame markers, bypass beats " +
            "must have scaled_value=0 with a non-finite-normal bypass_bits word, " +
            "numeric beats must have bypass_bits=0 and nonzero scaled_value, " +
            "and the full stream is drained before any reject decision is emitted"
        ),
        PortContract(
          "raw_read",
          PortDirection.Output,
          rawReadRequest(maxBlockSize),
          addressedRequest,
          "one parent-owned addressed request for each numeric position after " +
            "the complete captured block passes structural validation; bypass " +
            "positions never issue a raw read; requests are strictly in-order " +
            "by block position and identify the required exact full BlockTag " +
            "(frameId, blockIndex, itemCount, and lastBlock) plus the position " +
            "of the authoritative original binary32 stored word"
        ),
        PortContract(
          "raw_response",
          PortDirection.Input,
          rawReadResponse(maxBlockSize),
          addressedResponse,
          "one in-order response to each raw_read; the complete BlockTag and " +
            "position must match the outstanding request exactly, including " +
            "itemCount and lastBlock, and stored_bits must be an IEEE binary32 " +
            "finite normal for numeric positions; any identity mismatch is " +
            "ProtocolViolation and any non-finite-normal numeric raw word is " +
            "InternalError"
        ),
        PortContract(
          "decision",
          PortDirection.Output,
          decision(maxBlockSize),
          blockDecision,
          "exactly one stable backpressured tagged block decision per accepted " +
            "command after the full block has either been proved or rejected; " +
            "candidate_available is true only when every numeric position " +
            "passes the source-image identity check, odd-lattice quantization, " +
            "binary32 RNE reconstruction, and exact absolute-error proof, and " +
            "then numeric blocks publish scale/base with a positive odd step and " +
            "all-bypass success publishes the unique canonical descriptor " +
            "scale=0, base=0, step=1; every reject outcome publishes the full tag " +
            "with candidate_available=false and canonical-zero scale/base/step; " +
            "after the final captured beat, rejection precedence is " +
            "ProtocolViolation over UnsupportedConfig over MalformedStream over " +
            "prior capacity/status outcomes, while later raw provenance, " +
            "arithmetic overflow, proof failure, and composition-invariant " +
            "failures map to ProtocolViolation, ArithmeticOverflow, " +
            "ErrorBoundViolation or InternalError respectively; the parent " +
            "remains the sole owner of raw fallback selection and serialization"
        ),
        PortContract(
          "candidate",
          PortDirection.Output,
          candidate(maxBlockSize),
          frameData,
          "no candidate beat is visible unless the decision succeeds and is " +
            "accepted; then exactly tag.itemCount one-sample beats replay from " +
            "position zero in order, numeric positions carry a UInt64 odd- " +
            "lattice code with canonical-zero bypass_bits, bypass positions " +
            "carry the exact binary32 stored pattern with canonical-zero code, " +
            "and frameStart/frameEnd are rederived from the retained tag and " +
            "position; this proof-gated candidate is format-neutral, not a byte " +
            "stream, not a complete codec, and not a claim about throughput, " +
            "inverse reconstruction ownership, or raw storage"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound(
        "error_bound_bits on successful proved numeric positions"
      ),
      maxOutputPerInput = Some(maxBlockSize),
      inverse = None,
      reuseScope = ReuseScope.PipelineRecipe("binary32proof"),
      elaborationParameters = parameters(maxBlockSize),
      // This block composes several checked primitives plus parent-owned raw
      // replay. One global numeric policy would hide those separate roles and
      // overstate a byte-format or inverse guarantee, so the typed port
      // contracts above remain authoritative.
      numericOperationPolicy = None
    )
  }
}
