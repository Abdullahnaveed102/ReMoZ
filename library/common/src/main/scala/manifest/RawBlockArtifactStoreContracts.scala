/*
 * ReMoZ | manifest | RawBlockArtifactStoreContracts
 *
 * Native schema-1.7 contract for the generic exact raw block owner.
 * - Methods: blockTag, scalarInput, descriptor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for the generic exact raw block owner. */
object RawBlockArtifactStoreContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.storage.raw-block-artifact-store-addressed"
  )

  val descriptorSchema: String =
    "modularhwcomp.record.raw-block-artifact-descriptor"
  val readRequestSchema: String =
    "modularhwcomp.record.raw-block-artifact-read-request"
  val readResponseSchema: String =
    "modularhwcomp.record.raw-block-artifact-read-response"
  val releaseSchema: String =
    "modularhwcomp.record.raw-block-artifact-release"
  val blockTagSchema: String =
    "modularhwcomp.record.block-tag"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private val blockConfiguration = PortSemantics(
    PortRole.Configuration,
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
  private val blockStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.Combinational,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  private def checked(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ScalarFormat = {
    require(format != null, "raw block artifact format cannot be null")
    require(
      maxBlockSize >= 1 && maxBlockSize <= 4096,
      "raw block artifact capacity must be in [1, 4096]"
    )
    format
  }

  private def addressBits(maxBlockSize: Int): Int =
    math.max(1, Integer.SIZE - Integer.numberOfLeadingZeros(maxBlockSize - 1))

  private def commonBindings(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Vector[(String, String)] = Vector(
    "format" -> format.canonicalName,
    "max-block-size" -> maxBlockSize.toString,
    "sample-bits" -> format.storageBits.toString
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

  /** Canonical block identity shared with every configured block service. */
  def blockTag(maxBlockSize: Int): PayloadType.Record = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 4096,
      "raw block artifact capacity must be in [1, 4096]"
    )
    record(
      blockTagSchema,
      "block-capacity" -> maxBlockSize.toString,
      "block-index-bits" -> "32",
      "frame-id-bits" -> "16",
      "item-count-bits" -> "32",
      "last-block-bits" -> "1"
    )
  }

  def scalarInput(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.Scalar = {
    val source = checked(format, maxBlockSize)
    PayloadType.Scalar(
      source,
      lanes = 1,
      envelope = ScalarEnvelope.FramedSampleBeat
    )
  }

  def descriptor(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize)
    record(
      descriptorSchema,
      (commonBindings(source, maxBlockSize) ++ Vector(
        "availability-rule" -> "artifact-available-iff-selection-status-success",
        "field-00" -> "selection-status-uint4",
        "field-01" -> "artifact-available-uint1",
        "field-02" -> "tag-last-block-uint1",
        "field-03" -> "tag-item-count-uint32",
        "field-04" -> "tag-block-index-uint32",
        "field-05" -> "tag-frame-id-uint16",
        "outcome-cardinality" -> "one-per-accepted-configuration",
        "ownership" -> "successful-descriptor-transfer-until-exact-full-tag-release",
        "unavailable-ownership" -> "none"
      )): _*
    )
  }

  def readRequest(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize)
    record(
      readRequestSchema,
      (commonBindings(source, maxBlockSize) ++ Vector(
        "address-bits" -> addressBits(maxBlockSize).toString,
        "address-kind" -> "source-position",
        "field-00" -> s"position-uint${addressBits(maxBlockSize)}",
        "field-01" -> "tag-last-block-uint1",
        "field-02" -> "tag-item-count-uint32",
        "field-03" -> "tag-block-index-uint32",
        "field-04" -> "tag-frame-id-uint16",
        "identity" -> "exact-full-block-tag"
      )): _*
    )
  }

  def readResponse(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize)
    record(
      readResponseSchema,
      (commonBindings(source, maxBlockSize) ++ Vector(
        "address-bits" -> addressBits(maxBlockSize).toString,
        "field-00" -> s"stored-bits-${source.canonicalName}",
        "field-01" -> s"position-uint${addressBits(maxBlockSize)}",
        "field-02" -> "tag-last-block-uint1",
        "field-03" -> "tag-item-count-uint32",
        "field-04" -> "tag-block-index-uint32",
        "field-05" -> "tag-frame-id-uint16",
        "response-order" -> "one-outstanding-request-in-order",
        "value-domain" -> "exact-source-stored-pattern"
      )): _*
    )
  }

  def release(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.Record = {
    val source = checked(format, maxBlockSize)
    record(
      releaseSchema,
      (commonBindings(source, maxBlockSize) ++ Vector(
        "field-00" -> "tag-last-block-uint1",
        "field-01" -> "tag-item-count-uint32",
        "field-02" -> "tag-block-index-uint32",
        "field-03" -> "tag-frame-id-uint16",
        "ownership-rule" -> "exact-full-block-tag-after-read-drain"
      )): _*
    )
  }

  def store(
      format: ScalarFormat,
      maxBlockSize: Int = 64
  ): ModuleContract = {
    val source = checked(format, maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Exact addressed raw block artifact store",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          blockTag(maxBlockSize),
          blockConfiguration,
          "one authoritative full BlockTag per transaction; every accepted " +
            "configuration produces exactly one stable descriptor, while an " +
            "itemCount outside [1,maxBlockSize] produces a non-owning " +
            "UnsupportedConfig outcome and consumes no input beat"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          scalarInput(source, maxBlockSize),
          frameData,
          "exactly cfg.itemCount one-sample beats after a supported config; " +
            "nSamples must equal one, frameStart is true exactly at position " +
            "zero when blockIndex is zero, and frameEnd is true exactly at the " +
            "last position when lastBlock is true; the complete commanded " +
            "extent is consumed before a structural failure publishes one " +
            "non-owning ProtocolViolation outcome, with no partial read service"
        ),
        PortContract(
          "descriptor",
          PortDirection.Output,
          descriptor(source, maxBlockSize),
          blockMetadata,
          "one stable atomic outcome carrying the exact cfg tag; Success and " +
            "artifactAvailable=true mean every commanded stored pattern is " +
            "retained but addressed reads remain hidden until this descriptor " +
            "transfers; UnsupportedConfig or ProtocolViolation carries " +
            "artifactAvailable=false, owns no readable state, and returns the " +
            "store to idle only after its descriptor transfers"
        ),
        PortContract(
          "read",
          PortDirection.Input,
          readRequest(source, maxBlockSize),
          addressedRequest,
          "one request may be outstanding after a successful descriptor " +
            "transfer; exact full-tag identity and position less than itemCount " +
            "are mandatory, an asserted request fences release, and an invalid " +
            "request is consumed with ProtocolViolation while preserving the " +
            "live artifact and emitting no response"
        ),
        PortContract(
          "read_out",
          PortDirection.Output,
          readResponse(source, maxBlockSize),
          addressedResponse,
          "the exact retained stored pattern, full block tag, and source " +
            "position for the sole accepted request; every field remains stable " +
            "under backpressure"
        ),
        PortContract(
          "release",
          PortDirection.Input,
          release(source, maxBlockSize),
          ownership,
          "accepted only after a successful descriptor transfer when no read " +
            "is asserted and no synchronous-memory read or response is pending; " +
            "an exact full-tag match frees the owner, while a wrong tag is " +
            "consumed with ProtocolViolation and preserves the live artifact"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "next-cycle one-shot UnsupportedConfig for an invalid cfg or " +
            "ProtocolViolation after a malformed commanded capture, invalid " +
            "addressed read, or wrong release; the backpressured descriptor is " +
            "the authoritative transaction outcome"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          blockStatus,
          "high while capturing, publishing either outcome, retaining a live " +
            "artifact, servicing a read, or holding a backpressured response"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> source.canonicalName,
        "max-block-size" -> maxBlockSize.toString,
        "storage" -> "sync-read-memory"
      ),
      numericOperationPolicy = None
    )
  }
}
