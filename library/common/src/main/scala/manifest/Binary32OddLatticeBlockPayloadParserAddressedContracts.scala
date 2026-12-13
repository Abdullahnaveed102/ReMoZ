/*
 * ReMoZ | manifest | Binary32OddLatticeBlockPayloadParserAddressedContracts
 *
 * Native schema-1.7 revision-1.1 contract for the strict addressed BOL1 parser.
 * - Methods: command, descriptor, readRequest.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 revision-1.1 contract for the strict addressed BOL1 parser. */
object Binary32OddLatticeBlockPayloadParserAddressedContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-block-payload-parser-addressed"
  )

  val commandSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-block-parse-command"
  val descriptorSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-parsed-block-descriptor"
  val readRequestSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-parsed-block-read-request"
  val readResponseSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-parsed-block-read-response"
  val releaseSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-parsed-block-release"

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
  private val blockBytes = PortSemantics(
    PortRole.Data,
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
  private val blockStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.Combinational,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 64,
      "BOL1 payload parser capacity must be in [1, 64]"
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

  /** Full block identity plus the frame's exact binary32 error-bound pattern. */
  def command(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      commandSchema,
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> "error-bound-bits-binary32",
      "field-01" -> "tag-last-block-uint1",
      "field-02" -> "tag-item-count-uint32",
      "field-03" -> "tag-block-index-uint32",
      "field-04" -> "tag-frame-id-uint16",
      "identity" -> "exact-full-block-tag"
    )
  }

  /** Atomic ownership record for one completely validated parsed block. */
  def descriptor(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    val counts = countBits(maxBlockSize)
    record(
      descriptorSchema,
      "availability-rule" -> "artifact-available-iff-parse-status-success",
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> "parsed-block-byte-count-uint64",
      "field-01" -> s"numeric-count-uint$counts",
      "field-02" -> s"bypass-count-uint$counts",
      "field-03" -> "bit-width-uint7",
      "field-04" -> "step-uint64",
      "field-05" -> "base-sint64",
      "field-06" -> "scale-sint9",
      "field-07" -> "mode-uint8",
      "field-08" -> "parse-status-uint4",
      "field-09" -> "artifact-available-uint1",
      "field-10" -> "tag-last-block-uint1",
      "field-11" -> "tag-item-count-uint32",
      "field-12" -> "tag-block-index-uint32",
      "field-13" -> "tag-frame-id-uint16",
      "ownership" ->
        "readable-after-successful-descriptor-transfer-until-exact-full-tag-release",
      "unavailable-fields" -> "format-metadata-canonical-zero"
    )
  }

  /** Fully tagged request for one source position in the parsed block. */
  def readRequest(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      readRequestSchema,
      "address-bits" -> addressBits(maxBlockSize).toString,
      "address-kind" -> "parsed-source-position",
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> s"position-uint${addressBits(maxBlockSize)}",
      "field-01" -> "tag-last-block-uint1",
      "field-02" -> "tag-item-count-uint32",
      "field-03" -> "tag-block-index-uint32",
      "field-04" -> "tag-frame-id-uint16",
      "identity" -> "exact-full-block-tag"
    )
  }

  /** Mode-neutral raw-or-candidate response for one accepted position. */
  def readResponse(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    record(
      readResponseSchema,
      "address-bits" -> addressBits(maxBlockSize).toString,
      "block-capacity" -> maxBlockSize.toString,
      "field-00" -> "bypass-uint1",
      "field-01" -> "bypass-bits-binary32",
      "field-02" -> "code-uint64",
      "field-03" -> "raw-bits-binary32",
      "field-04" -> s"position-uint${addressBits(maxBlockSize)}",
      "field-05" -> "tag-last-block-uint1",
      "field-06" -> "tag-item-count-uint32",
      "field-07" -> "tag-block-index-uint32",
      "field-08" -> "tag-frame-id-uint16",
      "mode-canonicality" ->
        "raw-uses-only-raw-bits-candidate-uses-only-code-or-bypass-fields",
      "response-order" -> "one-outstanding-request-in-order"
    )
  }

  /** Exact full-tag release after all addressed work has drained. */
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

  def parser(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Strict addressed binary32 odd-lattice BOL1 block payload parser",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "command",
          PortDirection.Input,
          command(maxBlockSize),
          blockMetadata,
          "one authoritative full BlockTag plus the frame's positive finite " +
            "nonzero binary32 error-bound bits; itemCount must be in " +
            "[1,maxBlockSize], and the frame parent must derive the exact block " +
            "index, item count, and last-block flag from the validated BOL1 " +
            "header; every accepted command produces one owning or non-owning " +
            "descriptor before another command may start"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          Binary32OddLatticeFrameHeaderContracts.bytes,
          blockBytes,
          "exact scalar BOL1 block bytes with nBytes=1 and frameStart=false; raw " +
            "is mode 0, exact command itemCount, then source-order u32 little-" +
            "endian words; numeric and mixed use the exact 13-byte mode/count/" +
            "bitWidth/scale-s16le/base-s64le prefix, width in [0,64], scale in " +
            "[-149,127], an LSB-position-first mixed bitmap with canonical-zero " +
            "high padding and population strictly between zero and itemCount, " +
            "source-order numeric codes packed LSB-first with one canonical-zero " +
            "terminal padding, and ordered mixed bypass u32 little-endian words; " +
            "numeric has no bitmap or bypass, candidate maximum-code width must " +
            "equal the declared canonical width, candidate bytes must be strictly " +
            "fewer than raw bytes, and frameEnd is true exactly on the terminal " +
            "byte of a command tagged lastBlock; private local bitmap and code-" +
            "reservoir subframes synthesize their own markers and are never " +
            "confused with the surrounding BOL1 frame"
        ),
        PortContract(
          "descriptor",
          PortDirection.Output,
          descriptor(maxBlockSize),
          blockMetadata,
          "one stable atomic result with the exact full command tag; Success and " +
            "artifactAvailable=true publish mode, scale, base, re-derived positive " +
            "odd step, canonical bit width, bypass/numeric counts, and exact parsed " +
            "block byte count only after every prefix, bitmap, code, padding, " +
            "bypass, marker, cardinality, cost, and private-store completion check " +
            "succeeds; every reservoir code response is captured before validation, " +
            "only a validated code enters its unconditional single-write commit " +
            "state, and the finish acknowledgement is captured before validation; " +
            "registered byte-count, candidate-count, and canonical-width witnesses " +
            "must all pass before ownership publication; no descriptor and no " +
            "readable position exposes unvalidated block data early; a rejection " +
            "owns no readable artifact and carries canonical-zero format metadata"
        ),
        PortContract(
          "read",
          PortDirection.Input,
          readRequest(maxBlockSize),
          addressedRequest,
          "one request may be outstanding only after a successful descriptor " +
            "transfer; the exact full block tag and an in-range source position " +
            "are required, every asserted request fences release, and an invalid " +
            "request is consumed with ProtocolViolation while preserving the live " +
            "parsed artifact"
        ),
        PortContract(
          "read_out",
          PortDirection.Output,
          readResponse(maxBlockSize),
          addressedResponse,
          "the exact retained response for the accepted tag and position: raw mode " +
            "publishes rawBits with code, bypassBits, and bypass canonical zero; " +
            "numeric/mixed publishes canonical code or non-finite-normal exact " +
            "bypassBits with rawBits zero; all fields, full tag, and position remain " +
            "stable under backpressure"
        ),
        PortContract(
          "release",
          PortDirection.Input,
          release(maxBlockSize),
          ownership,
          "accepted only after the owning descriptor transferred and no request, " +
            "private memory read, or backpressured response remains; an exact full-" +
            "tag match frees the single private owner, while a wrong-tag release is " +
            "consumed with ProtocolViolation and preserves the live artifact"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "one-shot diagnostic for unsupported command metadata, malformed bytes, " +
            "failed bound/step derivation, private-child inconsistency, invalid " +
            "addressed access, or wrong release; a payload parse error aborts all " +
            "unpublished private state and exposes no partial block, but block bytes " +
            "have no local resynchronization marker, so the parent must abort and " +
            "discard the whole surrounding BOL1 frame before accepting another header"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          blockStatus,
          "high while retaining a command, parsing or validating any raw/numeric/" +
            "mixed section, driving private bitmap/reservoir/store work, publishing " +
            "a descriptor, owning the parsed block, servicing an addressed read, " +
            "holding a response, or waiting for exact full-tag release"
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
        "input-bytes-per-beat" -> "1",
        "internal-addressed-store" ->
          DenseSideFrameStorageContracts.addressedStoreIdentity.value,
        "internal-bitmap-parser" ->
          PositionFlagBitmapContracts.parserIdentity.value,
        "internal-bitmap-parser-max-positions" -> maxBlockSize.toString,
        "internal-code-reader" -> LsbReservoirContracts.readerIdentity.value,
        "internal-code-reader-max-field-bits" -> "64",
        "internal-code-reader-word-bits" -> "8",
        "internal-code-finish-retirement" -> "capture-validate",
        "internal-code-response-retirement" ->
          "capture-validate-unconditional-single-write-commit",
        "internal-final-validation" ->
          "registered-byte-count-candidate-count-canonical-width-witnesses",
        "internal-error-bound-decoder" ->
          PositiveBinary32ErrorBoundDecoderContracts.identity.value,
        "internal-radius-deriver" ->
          Binary32OddLatticeRadiusDeriverContracts.identity.value,
        "max-block-size" -> maxBlockSize.toString,
        "ownership" -> "single-private-full-tag-addressed"
      ),
      numericOperationPolicy = None
    )
  }
}
