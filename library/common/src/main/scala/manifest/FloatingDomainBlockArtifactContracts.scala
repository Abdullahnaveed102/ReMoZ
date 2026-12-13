/*
 * ReMoZ | manifest | FloatingDomainBlockArtifactContracts
 *
 * Define the contract for retained floating-point blocks.
 * - Describe the block and the addressed reads used to replay it.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.FloatingStoredPatternClassifier
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the capacity-aware floating-domain block owner and its
  * exact addressed replay client.
  *
  * The owner always retains the original stored patterns. It publishes a compact
  * dense-map/ordered-side service only when every exceptional stored pattern fits
  * `maxSideItems`; otherwise it publishes a successful raw-only ownership record
  * whose selection status is `CapacityExceeded`. The status describes the chosen
  * representation, not loss or transaction failure.
  *
  * Both modules operate on IEEE/bfloat stored patterns without floating-point
  * arithmetic. Their machine-readable numeric policy is therefore exact bits,
  * not exact numeric value: NaN payloads, signed zeros, subnormals, infinities,
  * and finite-normal encodings all survive the connected store/replay service.
  */
object FloatingDomainBlockArtifactContracts {
  val storeIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.storage.floating-domain-block-artifact-store-addressed"
  )
  val replayIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.storage.floating-domain-block-replay-addressed"
  )

  val descriptorSchema: String =
    "modularhwcomp.record.floating-domain-block-artifact-descriptor"
  val denseReadRequestSchema: String =
    "modularhwcomp.record.floating-domain-dense-read-request"
  val denseReadResponseSchema: String =
    "modularhwcomp.record.floating-domain-dense-read-response"
  val sideReadRequestSchema: String =
    "modularhwcomp.record.floating-domain-side-read-request"
  val sideReadResponseSchema: String =
    "modularhwcomp.record.floating-domain-side-read-response"
  val rawReadRequestSchema: String =
    "modularhwcomp.record.floating-domain-raw-read-request"
  val rawReadResponseSchema: String =
    "modularhwcomp.record.floating-domain-raw-read-response"
  val releaseSchema: String =
    "modularhwcomp.record.floating-domain-block-release"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val readRequest = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed,
    OrderingSemantics.ExplicitAddress
  )
  private val readResponse = PortSemantics(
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

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  private def checked(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): ScalarFormat = {
    val selected =
      FloatingStoredPatternClassifier.requireParameters(format).sourceFormat
    require(
      maxBlockSize >= 2 && maxBlockSize <= 64,
      "floating-domain artifact block capacity must be in [2, 64]"
    )
    require(
      maxSideItems >= 2 && maxSideItems <= maxBlockSize,
      "floating-domain artifact side capacity must be in [2, maxBlockSize]"
    )
    selected
  }

  private def indexBits(capacity: Int): Int =
    Integer.SIZE - Integer.numberOfLeadingZeros(capacity - 1)

  private def countBits(maxInclusive: Int): Int =
    Integer.SIZE - Integer.numberOfLeadingZeros(maxInclusive)

  private def commonBindings(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): Vector[(String, String)] = Vector(
    "format" -> format.canonicalName,
    "max-block-size" -> maxBlockSize.toString,
    "max-side-items" -> maxSideItems.toString,
    "sample-bits" -> format.storageBits.toString
  )

  def descriptor(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize, maxSideItems)
    record(
      descriptorSchema,
      (commonBindings(source, maxBlockSize, maxSideItems) ++ Vector(
        "block-index-bits" -> "32",
        "bypass-count-bits" -> countBits(maxBlockSize).toString,
        "compact-mode" -> "dense-map-plus-ordered-exact-side",
        "fallback-mode" -> "raw-only-capacity-exceeded",
        "frame-id-bits" -> "16",
        "item-count-bits" -> "32",
        "ownership" -> "retained-until-exact-frame-and-block-release",
        "selection" -> "compact-iff-bypass-count-fits-side-capacity"
      )): _*
    )
  }

  def denseReadRequest(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize, maxSideItems)
    record(
      denseReadRequestSchema,
      (commonBindings(source, maxBlockSize, maxSideItems) ++ Vector(
        "address-bits" -> indexBits(maxBlockSize).toString,
        "address-kind" -> "source-position"
      )): _*
    )
  }

  def denseReadResponse(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize, maxSideItems)
    record(
      denseReadResponseSchema,
      (commonBindings(source, maxBlockSize, maxSideItems) ++ Vector(
        "markers" -> "derived-first-and-last-active-position",
        "needs-side" -> "true-iff-zero-dense-sentinel",
        "response-for" -> "dense-read",
        "value-domain" -> "finite-normal-or-zero-sentinel"
      )): _*
    )
  }

  def sideReadRequest(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize, maxSideItems)
    record(
      sideReadRequestSchema,
      (commonBindings(source, maxBlockSize, maxSideItems) ++ Vector(
        "address-bits" -> indexBits(maxSideItems).toString,
        "address-kind" -> "ordered-bypass-index"
      )): _*
    )
  }

  def sideReadResponse(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize, maxSideItems)
    record(
      sideReadResponseSchema,
      (commonBindings(source, maxBlockSize, maxSideItems) ++ Vector(
        "response-for" -> "side-read",
        "value-domain" -> "exact-non-finite-normal-stored-pattern"
      )): _*
    )
  }

  def rawReadRequest(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize, maxSideItems)
    record(
      rawReadRequestSchema,
      (commonBindings(source, maxBlockSize, maxSideItems) ++ Vector(
        "address-bits" -> indexBits(maxBlockSize).toString,
        "address-kind" -> "source-position"
      )): _*
    )
  }

  def rawReadResponse(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize, maxSideItems)
    record(
      rawReadResponseSchema,
      (commonBindings(source, maxBlockSize, maxSideItems) ++ Vector(
        "position-bits" -> indexBits(maxBlockSize).toString,
        "response-for" -> "raw-read",
        "value-domain" -> "exact-source-stored-pattern"
      )): _*
    )
  }

  def release(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize, maxSideItems)
    record(
      releaseSchema,
      (commonBindings(source, maxBlockSize, maxSideItems) ++ Vector(
        "block-index-bits" -> "32",
        "frame-id-bits" -> "16",
        "ownership-rule" -> "exact-live-frame-and-block"
      )): _*
    )
  }

  private def exactStoredBitsPolicy(
      format: ScalarFormat
  ): NumericOperationPolicy = NumericOperationPolicy(
    rounding = RoundingMode.Exact,
    nan = NaNPolicy.PreservePayload,
    infinity = InfinityPolicy.Preserve,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.NotApplicable,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = format,
    errorGuarantee = ErrorGuarantee.ExactBits
  )

  private def parameters(
      format: ScalarFormat,
      maxBlockSize: Int,
      maxSideItems: Int,
      extras: (String, String)*
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      (commonBindings(format, maxBlockSize, maxSideItems).filterNot(
        _._1 == "sample-bits") ++ extras): _*
    )

  def store(
      format: ScalarFormat,
      maxBlockSize: Int = 64,
      maxSideItems: Int = 16,
      useExplicitBlockRam: Boolean = false
  ): ModuleContract = {
    val source = checked(format, maxBlockSize, maxSideItems)
    ModuleContract(
      identity = storeIdentity,
      displayName = "Capacity-aware addressed floating-domain block artifact store",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          PayloadType.Block(source, maxBlockSize), blockData,
          "one bounded stored-pattern block with itemCount in [1, maxBlockSize] " +
            "and canonical-zero inactive sample lanes; the block is retained " +
            "before either representation is published"
        ),
        PortContract(
          "descriptor", PortDirection.Output,
          descriptor(source, maxBlockSize, maxSideItems), blockMetadata,
          "one stable owner record after the complete bypass count is known; " +
            "compact mode is published iff the ordered exact side fits, otherwise " +
            "CapacityExceeded truthfully selects raw-only service; raw access is " +
            "available in both modes and no read is admitted before transfer"
        ),
        PortContract(
          "dense_read", PortDirection.Input,
          denseReadRequest(source, maxBlockSize, maxSideItems), readRequest,
          "one in-range source position may be outstanding in compact mode; an " +
            "asserted request has priority over release, while raw-only compact " +
            "requests are consumed with ProtocolViolation and no response"
        ),
        PortContract(
          "dense_out", PortDirection.Output,
          denseReadResponse(source, maxBlockSize, maxSideItems), readResponse,
          "the exact finite-normal stored pattern or canonical zero side sentinel " +
            "for the accepted source position, with derived first/last markers; " +
            "held stable under backpressure"
        ),
        PortContract(
          "side_read", PortDirection.Input,
          sideReadRequest(source, maxBlockSize, maxSideItems), readRequest,
          "one in-range ordered bypass index may be outstanding in compact mode; " +
            "an asserted request has priority over release, while raw-only compact " +
            "requests are consumed with ProtocolViolation and no response"
        ),
        PortContract(
          "side_out", PortDirection.Output,
          sideReadResponse(source, maxBlockSize, maxSideItems), readResponse,
          "the exact signed-zero, subnormal, infinity, or NaN stored pattern for " +
            "the accepted ordered side index, held stable under backpressure"
        ),
        PortContract(
          "raw_read", PortDirection.Input,
          rawReadRequest(source, maxBlockSize, maxSideItems), readRequest,
          "one in-range source position may be outstanding after descriptor " +
            "transfer in either mode; invalid requests are consumed with no " +
            "response and an asserted request has priority over release"
        ),
        PortContract(
          "raw_out", PortDirection.Output,
          rawReadResponse(source, maxBlockSize, maxSideItems), readResponse,
          "the accepted source position and its exact original stored pattern, " +
            "registered and held stable until accepted"
        ),
        PortContract(
          "release", PortDirection.Input,
          release(source, maxBlockSize, maxSideItems), ownership,
          "accepted only after descriptor transfer when asserted reads, pending " +
            "memory work, and held responses are clear; an exact frameId and " +
            "blockIndex match frees the owner, while a mismatch retains it"
        ),
        PortContract(
          "error", PortDirection.Output,
          errorPayload, blockError,
          "same-transfer unbackpressured input, build, read, or release status; " +
            "build faults abort unpublished state, while invalid live reads and " +
            "wrong-tag release preserve the published owner"
        ),
        PortContract(
          "busy", PortDirection.Output,
          busyPayload, blockStatus,
          "high while scanning or building, while a descriptor is held, or while " +
            "the transferred owner or a raw response remains live"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(replayIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        source,
        maxBlockSize,
        maxSideItems,
        "use-explicit-block-ram" -> useExplicitBlockRam.toString
      ),
      numericOperationPolicy = Some(exactStoredBitsPolicy(source))
    )
  }

  def replay(
      format: ScalarFormat,
      maxBlockSize: Int = 64,
      maxSideItems: Int = 16
  ): ModuleContract = {
    val source = checked(format, maxBlockSize, maxSideItems)
    ModuleContract(
      identity = replayIdentity,
      displayName = "Exact addressed floating-domain block replay client",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "descriptor", PortDirection.Input,
          descriptor(source, maxBlockSize, maxSideItems), blockMetadata,
          "one owner record with nonzero bounded itemCount, bypassCount no greater " +
            "than itemCount, and a self-consistent Success compact or " +
            "CapacityExceeded raw-only selection"
        ),
        PortContract(
          "dense_read", PortDirection.Output,
          denseReadRequest(source, maxBlockSize, maxSideItems), readRequest,
          "one stable source-position request at a time while replaying a compact " +
            "artifact; a silent legal owner has no timeout"
        ),
        PortContract(
          "dense_in", PortDirection.Input,
          denseReadResponse(source, maxBlockSize, maxSideItems), readResponse,
          "the sole outstanding dense response; first/last markers and exact " +
            "side cardinality are checked before block completion"
        ),
        PortContract(
          "side_read", PortDirection.Output,
          sideReadRequest(source, maxBlockSize, maxSideItems), readRequest,
          "one stable ordered side request only when its dense position requires " +
            "side data and the declared bypass count still has capacity"
        ),
        PortContract(
          "side_in", PortDirection.Input,
          sideReadResponse(source, maxBlockSize, maxSideItems), readResponse,
          "the sole outstanding exact side response for a side-requiring dense " +
            "position; no side response is consumed for a finite-normal position"
        ),
        PortContract(
          "raw_read", PortDirection.Output,
          rawReadRequest(source, maxBlockSize, maxSideItems), readRequest,
          "one stable source-position request at a time for a raw-only artifact; " +
            "a silent legal owner has no timeout"
        ),
        PortContract(
          "raw_in", PortDirection.Input,
          rawReadResponse(source, maxBlockSize, maxSideItems), readResponse,
          "the sole outstanding raw response; its explicit position must equal " +
            "the requested sequential source position"
        ),
        PortContract(
          "release", PortDirection.Output,
          release(source, maxBlockSize, maxSideItems), ownership,
          "one stable exact frameId and blockIndex release after the final output " +
            "transfers or after malformed descriptor/response recovery"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.BlockSample(source, maxBlockSize), blockData,
          "one exact stored pattern per source position with the original block " +
            "identity and regenerated block/frame markers; compact and raw-only " +
            "artifacts are observationally bit-identical on valid service traffic"
        ),
        PortContract(
          "error", PortDirection.Output,
          errorPayload, blockError,
          "registered one-cycle UnsupportedConfig for a malformed descriptor or " +
            "ProtocolViolation for response position, markers, or side-count " +
            "mismatch; no mismatching final block sample is released"
        ),
        PortContract(
          "busy", PortDirection.Output,
          busyPayload, blockStatus,
          "high from descriptor acceptance through sequential service, output " +
            "backpressure, and release acceptance"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxBlockSize),
      inverse = Some(storeIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(source, maxBlockSize, maxSideItems),
      numericOperationPolicy = Some(exactStoredBitsPolicy(source))
    )
  }
}
