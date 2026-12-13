/*
 * ReMoZ | manifest | Binary32OddLatticeBlockCostContracts
 *
 * Native schema-1.7 contract for exact frozen-BOL1 block byte accounting.
 * - Methods: result, calculator.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for exact frozen-BOL1 block byte accounting. */
object Binary32OddLatticeBlockCostContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-block-cost-calculator"
  )

  val resultSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-block-cost-result"

  val rawMode: Int = 0x00
  val denseCandidateMode: Int = 0x01
  val mixedCandidateMode: Int = 0x02
  val rawPrefixBytes: Int = 2
  val candidatePrefixBytes: Int = 13

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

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

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 64,
      "BOL1 block-cost capacity must be in [1, 64]"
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

  /** Exact scalar result; every serialized bit/byte count is carried as UInt64. */
  def result(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      resultSchema,
      "all-bypass-policy" -> "raw-only",
      "bitmap-order" -> "lsb-position-first-zero-high-padding",
      "byte-count-bits" -> "64",
      "candidate-cost-formula" ->
        "thirteen-plus-optional-bitmap-plus-byte-rounded-numeric-codes-plus-four-byte-bypasses",
      "candidate-dense-mode" -> f"0x$denseCandidateMode%02x",
      "candidate-fixed-prefix-bytes" -> candidatePrefixBytes.toString,
      "candidate-mixed-mode" -> f"0x$mixedCandidateMode%02x",
      "candidate-prefix-grammar" ->
        "mode-u8-item-count-u8-bit-width-u8-scale-s16le-base-s64le",
      "code-order" -> "increasing-position-bypass-skipping-lsb-first",
      "field-00" -> "candidate-block-byte-count-uint64",
      "field-01" -> "raw-block-byte-count-uint64",
      "field-02" -> "bypass-byte-count-uint64",
      "field-03" -> "code-byte-count-uint64",
      "field-04" -> "code-bit-count-uint64",
      "field-05" -> "bitmap-byte-count-uint64",
      "field-06" -> s"numeric-count-uint${countBits(maxBlockSize)}",
      "field-07" -> "candidate-mode-uint8",
      "field-08" -> s"bypass-count-uint${countBits(maxBlockSize)}",
      "field-09" -> "bit-width-uint7",
      "field-10" -> "step-uint64",
      "field-11" -> "base-sint64",
      "field-12" -> "scale-sint9",
      "field-13" -> "selection-status-uint4",
      "field-14" -> "candidate-cost-available-uint1",
      "field-15" -> "candidate-owner-live-uint1",
      "field-16" -> "raw-cost-available-uint1",
      "field-17" -> "tag-last-block-uint1",
      "field-18" -> "tag-item-count-uint32",
      "field-19" -> "tag-block-index-uint32",
      "field-20" -> "tag-frame-id-uint16",
      "frame-header-accounting" -> "excluded-common-20-byte-prefix",
      "max-block-size" -> maxBlockSize.toString,
      "raw-cost-formula" -> "two-byte-prefix-plus-four-bytes-per-item",
      "raw-mode" -> f"0x$rawMode%02x",
      "raw-prefix-bytes" -> rawPrefixBytes.toString,
      "candidate-owner-live-semantics" ->
        "advertised-readable-owner-independent-of-cost-validity",
      "candidate-owner-metadata-semantics" ->
        "exact-source-descriptor-when-owner-live-canonical-zero-otherwise",
      "step-wire-policy" ->
        "carried-exactly-from-owner-descriptor",
      "serialized-step-policy" ->
        "omitted-rederive-exactly-from-frame-error-bound-and-block-scale",
      "full-tag-policy" ->
        "carried-exactly-from-owner-descriptor"
    )
  }

  /** Contract for Binary32OddLatticeBlockCostCalculator. */
  def calculator(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Exact binary32 odd-lattice BOL1 block byte cost",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "descriptor",
          PortDirection.Input,
          Binary32OddLatticeCandidateArtifactStoreContracts.descriptor(
            maxBlockSize
          ),
          blockMetadata,
          "one atomic durable-owner descriptor with itemCount in " +
            "[1,maxBlockSize]; candidateAvailable must equal Success; " +
            "unavailable candidate-only fields must be canonical zero; a " +
            "successful descriptor must carry scale in [-149,127], positive " +
            "odd step, bitWidth in [0,64], bypassCount no greater than " +
            "itemCount, and the exact all-bypass descriptor " +
            "scale=0, base=0, step=1, bitWidth=0"
        ),
        PortContract(
          "cost",
          PortDirection.Output,
          result(maxBlockSize),
          blockMetadata,
          "one stable exact cost result with the full input tag; raw cost is " +
            "2+4*N bytes and remains available for a structurally valid " +
            "unavailable candidate; a canonical successful candidate with at " +
            "least one numeric position carries dense mode 0x01 when B=0 or " +
            "mixed mode 0x02 when B>0 and exact cost " +
            "13+(B>0?ceil(N/8):0)+ceil((N-B)*W/8)+4*B; all-bypass is " +
            "a legal successful owner outcome but is raw-only with candidate " +
            "cost unavailable; candidateOwnerLive preserves the descriptor's " +
            "advertised readable ownership independently of cost validity, " +
            "including all-bypass and malformed advertised owners; every live " +
            "owner carries its exact scale, base, step, bitWidth, and " +
            "bypassCount while a non-owner carries canonical zeros; the full " +
            "BlockTag and every count remain exact, every count excludes the " +
            "common 20-byte frame prefix, and the result remains stable under " +
            "backpressure"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "next-cycle one-shot ProtocolViolation for an invalid accepted " +
            "descriptor; the accompanying result suppresses candidate cost, " +
            "sets selectionStatus=ProtocolViolation, and preserves exact raw " +
            "availability and cost if and only if itemCount remains supported; " +
            "an advertised candidate owner remains explicitly live and carries " +
            "its exact source descriptor metadata so downstream cleanup can " +
            "release it, while an unavailable candidate remains a canonical " +
            "zero non-owner; no sample or artifact read is performed and a " +
            "subsequent legal descriptor may recover"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "candidate-fixed-prefix-bytes" -> candidatePrefixBytes.toString,
        "format" -> ScalarFormat.binary32.canonicalName,
        "frame-header-bytes-excluded" ->
          Binary32OddLatticeFrameHeaderContracts.headerBytes.toString,
        "max-block-size" -> maxBlockSize.toString,
        "raw-prefix-bytes" -> rawPrefixBytes.toString
      ),
      numericOperationPolicy = None
    )
  }
}
