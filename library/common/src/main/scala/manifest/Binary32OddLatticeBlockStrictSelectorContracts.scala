/*
 * ReMoZ | manifest | Binary32OddLatticeBlockStrictSelectorContracts
 *
 * Native schema-1.7 contract for strict BOL1 raw/candidate selection.
 * - Methods: result, selector.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for strict BOL1 raw/candidate selection. */
object Binary32OddLatticeBlockStrictSelectorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-block-strict-selector"
  )

  val resultSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-block-selection-result"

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
      "BOL1 strict-selector capacity must be in [1, 64]"
    )
    maxBlockSize
  }

  private def countBits(maxBlockSize: Int): Int = {
    checkedCapacity(maxBlockSize)
    Integer.SIZE - Integer.numberOfLeadingZeros(maxBlockSize)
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

  /** Physical decision token with independent raw and candidate ownership. */
  def result(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      resultSchema,
      "block-capacity" -> maxBlockSize.toString,
      "candidate-selection-rule" ->
        "canonical-candidate-byte-count-strictly-less-than-raw",
      "field-00" -> "selected-block-byte-count-uint64",
      "field-01" -> "candidate-block-byte-count-uint64",
      "field-02" -> "raw-block-byte-count-uint64",
      "field-03" -> "bypass-byte-count-uint64",
      "field-04" -> "code-byte-count-uint64",
      "field-05" -> "code-bit-count-uint64",
      "field-06" -> "bitmap-byte-count-uint64",
      "field-07" -> s"numeric-count-uint${countBits(maxBlockSize)}",
      "field-08" -> s"bypass-count-uint${countBits(maxBlockSize)}",
      "field-09" -> "bit-width-uint7",
      "field-10" -> "step-uint64",
      "field-11" -> "base-sint64",
      "field-12" -> "scale-sint9",
      "field-13" -> "selected-mode-uint8",
      "field-14" -> "candidate-status-uint4",
      "field-15" -> "selection-status-uint4",
      "field-16" -> "serialize-available-uint1",
      "field-17" -> "candidate-owner-live-uint1",
      "field-18" -> "raw-owner-live-uint1",
      "field-19" -> "candidate-tag-last-block-uint1",
      "field-20" -> "candidate-tag-item-count-uint32",
      "field-21" -> "candidate-tag-block-index-uint32",
      "field-22" -> "candidate-tag-frame-id-uint16",
      "field-23" -> "raw-tag-last-block-uint1",
      "field-24" -> "raw-tag-item-count-uint32",
      "field-25" -> "raw-tag-block-index-uint32",
      "field-26" -> "raw-tag-frame-id-uint16",
      "join-identity" -> "exact-all-four-block-tag-fields",
      "raw-fallback-rule" ->
        "candidate-unavailable-all-bypass-tie-or-candidate-local-failure",
      "terminal-rule" ->
        "raw-owner-unusable-or-full-tag-mismatch",
      "serializable-owner-release-rule" ->
        "parent-releases-each-live-owner-by-independent-returned-full-tag-after-serializer-commit",
      "terminal-owner-release-rule" ->
        "parent-releases-each-live-owner-by-independent-returned-full-tag-after-terminal-decision-handling"
    )
  }

  def selector(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Strict binary32 odd-lattice BOL1 block selector",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "raw_descriptor",
          PortDirection.Input,
          RawBlockArtifactStoreContracts.descriptor(
            ScalarFormat.binary32,
            maxBlockSize
          ),
          blockMetadata,
          "one independently reserved raw-owner outcome; exact full BlockTag " +
            "identity is required, artifactAvailable must agree with Success, " +
            "and only a supported live owner authorizes serialization"
        ),
        PortContract(
          "cost",
          PortDirection.Input,
          Binary32OddLatticeBlockCostContracts.result(maxBlockSize),
          blockMetadata,
          "one independently reserved enriched candidate-cost token carrying " +
            "its full tag, exact grammar costs, candidate metadata, and a " +
            "candidateOwnerLive flag independent of candidate serializability"
        ),
        PortContract(
          "decision",
          PortDirection.Output,
          result(maxBlockSize),
          blockMetadata,
          "one stable decision after both reservations, published through " +
            "registered multi-cycle cost-arithmetic and canonicality/choice " +
            "stages; consumers must use ready/valid and must not assume a fixed " +
            "response latency; all four tag fields must match; a canonical " +
            "candidate wins only when its exact byte count is strictly smaller " +
            "than recomputed raw cost 2+4*N; ties, unavailable candidates, " +
            "all-bypass candidates, and candidate-local malformation choose raw; " +
            "a missing or malformed raw owner or tag mismatch is terminal; " +
            "separate owner-live flags and tags survive every result; for " +
            "serializeAvailable=true the parent releases each live owner by its " +
            "returned full tag only after serializer commit; for a terminal " +
            "serializeAvailable=false result the parent consumes and handles the " +
            "terminal decision, then releases each live owner by its returned " +
            "full tag without waiting for a serializer commit"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "decision-aligned one-shot diagnostic after registered analysis for a " +
            "terminal join or malformed candidate/cost token; candidate-local " +
            "failure still produces a serializable raw decision when the joined " +
            "raw owner is valid, while clean raw fallbacks produce no error"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          blockStatus,
          "high while either one-entry input reservation, an internal registered " +
            "analysis phase, or the stable output decision is retained"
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
        "selection-policy" -> "strict-smaller-raw-wins-tie"
      ),
      numericOperationPolicy = None
    )
  }
}
