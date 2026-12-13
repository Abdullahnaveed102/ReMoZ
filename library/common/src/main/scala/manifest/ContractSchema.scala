/*
 * ReMoZ | manifest | ContractSchema
 *
 * Machine-readable schema revision; revisions never appear in class names.
 * - Methods: accepts, parse, requireValid.
 */

package modularhwcomp.manifest.schema

import modularhwcomp.api.{ScalarCompatibility, ScalarFormat}
import modularhwcomp.manifest.{
  CorrectnessClass,
  ModuleManifest,
  ReuseScope,
  StallBehavior,
  StateScope,
  StreamDomain
}

/** Machine-readable schema revision; revisions never appear in class names. */
final case class SchemaRevision(major: Int, minor: Int) {
  require(major >= 1, "schema major revision must be positive")
  require(minor >= 0, "schema minor revision cannot be negative")
}

/**
  * Identifies the schema used to describe a module contract. Minor revisions
  * are additive; required capabilities make unsupported additions explicit.
  */
final case class SchemaDescriptor(
    name: String,
    revision: SchemaRevision,
    capabilities: Set[String] = Set.empty
) {
  require(ModuleIdentity.isCanonical(name), s"schema name '$name' is not canonical")
  require(capabilities.forall(ModuleIdentity.isCanonical), "capabilities must be canonical IDs")

  def accepts(document: SchemaDescriptor): Either[String, Unit] = {
    if (name != document.name)
      Left(s"schema mismatch: reader=$name document=${document.name}")
    else if (revision.major != document.revision.major)
      Left(
        s"unsupported major schema revision: reader=${revision.major} " +
          s"document=${document.revision.major}"
      )
    else if (!document.capabilities.subsetOf(capabilities))
      Left(
        s"unsupported required capabilities: " +
          (document.capabilities -- capabilities).toVector.sorted.mkString(",")
      )
    else Right(())
  }
}

object ContractSchema {
  val numericBlockRecordsRevision: SchemaRevision = SchemaRevision(1, 2)
  val numericBlockRecordsCapability: String =
    "modularhwcomp.capability.numeric-block-records"
  val scalarBlockRecordsRevision: SchemaRevision = SchemaRevision(1, 3)
  val scalarBlockRecordsCapability: String =
    "modularhwcomp.capability.scalar-block-records"
  val numericOperationPoliciesRevision: SchemaRevision = SchemaRevision(1, 4)
  val numericOperationPoliciesCapability: String =
    "modularhwcomp.capability.numeric-operation-policies"
  val numericOperationPolicyApplicabilityRevision: SchemaRevision =
    SchemaRevision(1, 5)
  val numericOperationPolicyApplicabilityCapability: String =
    "modularhwcomp.capability.numeric-operation-policy-applicability-enforcement"
  val framedNumericRecordsRevision: SchemaRevision = SchemaRevision(1, 6)
  val framedNumericRecordsCapability: String =
    "modularhwcomp.capability.framed-numeric-records"
  val numericExactValueGuaranteeRevision: SchemaRevision = SchemaRevision(1, 6)
  val numericExactValueGuaranteeCapability: String =
    "modularhwcomp.capability.numeric-exact-value-guarantee"
  val scopedNumericSemanticsRevision: SchemaRevision = SchemaRevision(1, 7)
  val scopedNumericSemanticsCapability: String =
    "modularhwcomp.capability.scoped-numeric-semantics"

  val moduleContract: SchemaDescriptor = SchemaDescriptor(
    "modularhwcomp.module-contract",
    framedNumericRecordsRevision,
    Set(
      "modularhwcomp.capability.elaboration-parameters",
      framedNumericRecordsCapability,
      numericBlockRecordsCapability,
      numericExactValueGuaranteeCapability,
      numericOperationPoliciesCapability,
      numericOperationPolicyApplicabilityCapability,
      scalarBlockRecordsCapability,
      "modularhwcomp.capability.scalar-formats",
      "modularhwcomp.capability.port-semantics"
    )
  )

  /**
    * Additive schema-1.7 reader/descriptor.  The schema-1.6 descriptor above
    * remains frozen so existing documents do not silently claim scoped field
    * semantics that they cannot express.
    */
  val moduleContract17: SchemaDescriptor = moduleContract.copy(
    revision = scopedNumericSemanticsRevision,
    capabilities = moduleContract.capabilities + scopedNumericSemanticsCapability
  )

  /** Reader used by registries that accept every supported 1.x document. */
  val latestModuleContract: SchemaDescriptor = moduleContract17
}

/** Stable textual identity for a module type, independent of implementation. */
final class ModuleIdentity private (val value: String) {
  override def equals(other: Any): Boolean = other match {
    case that: ModuleIdentity => value == that.value
    case _ => false
  }
  override def hashCode(): Int = value.hashCode
  override def toString: String = value
}

object ModuleIdentity {
  private val canonicalPattern =
    "[a-z][a-z0-9-]*(\\.[a-z][a-z0-9-]*)+"

  private val revisionSuffixPattern = ".*([.-]v[0-9]+)$"

  private[schema] def isCanonical(value: String): Boolean =
    value != null && value.matches(canonicalPattern) &&
      !value.matches(revisionSuffixPattern)

  def parse(value: String): Either[String, ModuleIdentity] = {
    if (!isCanonical(value))
      Left(
        s"module ID '$value' must contain at least two lowercase dot-separated " +
          "segments, use digits/hyphens only inside semantic names, and omit revision suffixes"
      )
    else Right(new ModuleIdentity(value))
  }

  def requireValid(value: String): ModuleIdentity =
    parse(value).fold(message => throw new IllegalArgumentException(message), identity)
}

/** Functional taxonomy used independently from generic/family/format reuse scope. */
sealed trait ModuleCategory { def id: String }
object ModuleCategory {
  case object InterfaceAdapter extends ModuleCategory {
    override val id: String = "interface-adapter"
  }
  case object ProtocolController extends ModuleCategory {
    override val id: String = "protocol-controller"
  }
  case object StorageBuffering extends ModuleCategory {
    override val id: String = "storage-buffering"
  }
  case object BlockScheduling extends ModuleCategory {
    override val id: String = "block-scheduling"
  }
  case object QuantizationTransform extends ModuleCategory {
    override val id: String = "quantization-transform"
  }
  case object PredictionStatistics extends ModuleCategory {
    override val id: String = "prediction-statistics"
  }
  case object BitstreamEntropy extends ModuleCategory {
    override val id: String = "bitstream-entropy"
  }
  case object FormatEncapsulation extends ModuleCategory {
    override val id: String = "format-encapsulation"
  }

  val all: Vector[ModuleCategory] = Vector(
    InterfaceAdapter,
    ProtocolController,
    StorageBuffering,
    BlockScheduling,
    QuantizationTransform,
    PredictionStatistics,
    BitstreamEntropy,
    FormatEncapsulation
  )
}

/** Structural interface profile. The functional category remains orthogonal. */
sealed trait InterfaceProfile { def id: String }
object InterfaceProfile {
  case object BeatTransform extends InterfaceProfile {
    override val id: String = "beat-transform"
  }
  case object BlockTransform extends InterfaceProfile {
    override val id: String = "block-transform"
  }
  case object FrameTransform extends InterfaceProfile {
    override val id: String = "frame-transform"
  }
  case object FormatBoundary extends InterfaceProfile {
    override val id: String = "format-boundary"
  }
  case object AddressedStore extends InterfaceProfile {
    override val id: String = "addressed-store"
  }
  case object ProtocolControl extends InterfaceProfile {
    override val id: String = "protocol-control"
  }
}

sealed trait PortDirection { def id: String }
object PortDirection {
  case object Input extends PortDirection { override val id: String = "input" }
  case object Output extends PortDirection { override val id: String = "output" }
}

sealed trait PortRole { def id: String }
object PortRole {
  case object Data extends PortRole { override val id: String = "data" }
  case object Configuration extends PortRole { override val id: String = "configuration" }
  case object Metadata extends PortRole { override val id: String = "metadata" }
  case object Sideband extends PortRole { override val id: String = "sideband" }
  case object Status extends PortRole { override val id: String = "status" }
}

sealed trait TransferProtocol { def id: String }
object TransferProtocol {
  case object ReadyValid extends TransferProtocol { override val id: String = "ready-valid" }
  case object RequestResponse extends TransferProtocol {
    override val id: String = "request-response"
  }
  case object ValidPulse extends TransferProtocol { override val id: String = "valid-pulse" }
  case object Combinational extends TransferProtocol {
    override val id: String = "combinational"
  }
}

sealed trait BoundarySemantics { def id: String }
object BoundarySemantics {
  case object Beat extends BoundarySemantics { override val id: String = "beat" }
  case object Block extends BoundarySemantics { override val id: String = "block" }
  case object Frame extends BoundarySemantics { override val id: String = "frame" }
  case object Configuration extends BoundarySemantics {
    override val id: String = "configuration"
  }
  case object Addressed extends BoundarySemantics { override val id: String = "addressed" }
}

sealed trait OrderingSemantics { def id: String }
object OrderingSemantics {
  case object InOrder extends OrderingSemantics { override val id: String = "in-order" }
  case object ExplicitAddress extends OrderingSemantics {
    override val id: String = "explicit-address"
  }
  case object Unordered extends OrderingSemantics { override val id: String = "unordered" }
}

sealed trait BitOrder { def id: String }
object BitOrder {
  case object LeastSignificantFirst extends BitOrder { override val id: String = "lsb-first" }
  case object MostSignificantFirst extends BitOrder { override val id: String = "msb-first" }
}

/** Physical wrapper used to carry one logical scalar stream. */
sealed trait ScalarEnvelope { def id: String }
object ScalarEnvelope {
  /** Plain `Input/Output(UInt(width.W))` with no ready/valid handshake. */
  case object BareCombinational extends ScalarEnvelope {
    override val id: String = "bare-combinational"
  }

  /** `Decoupled(UInt(width.W))`: no lane count or frame-marker fields in RTL. */
  case object BareDecoupled extends ScalarEnvelope {
    override val id: String = "bare-decoupled"
  }

  /** `Decoupled(new SampleBeat(lanes, width))` with explicit frame markers. */
  case object FramedSampleBeat extends ScalarEnvelope {
    override val id: String = "framed-sample-beat"
  }

  /** `Decoupled(new CodeBeat(lanes, width))` with explicit frame markers. */
  case object FramedCodeBeat extends ScalarEnvelope {
    override val id: String = "framed-code-beat"
  }
}

/** Canonical shape parameter attached to a semantic record payload. */
final case class RecordParameterBinding(name: String, value: String) {
  require(
    name != null && name.matches("[a-z][a-z0-9-]*"),
    s"record parameter name '$name' is not canonical"
  )
  require(
    value != null && value.matches("[a-z0-9][a-z0-9-]*"),
    s"record parameter value '$value' is not canonical"
  )
}

/** Shared canonical grammar for instance and contract parameter bindings. */
object CanonicalParameterBinding {
  private val keyPattern = "[a-z][a-z0-9-]*"
  private val valuePattern = "[a-z0-9][a-z0-9.:-]*"
  private val unstableValues = Set("current", "default", "latest", "new", "old")
  private val revisionValuePattern = "v[0-9]+"
  private val revisionKeys = Set("revision", "schema-version", "version")

  def validate(name: String, value: String): Either[String, Unit] = {
    if (name == null || value == null ||
        !name.matches(keyPattern) || !value.matches(valuePattern))
      Left(s"noncanonical parameter binding '$name=$value'")
    else if (revisionKeys.contains(name))
      Left(s"'$name' belongs to contract/schema metadata, not parameter identity")
    else if (unstableValues.contains(value) || value.matches(revisionValuePattern))
      Left(s"parameter '$name' uses unstable value '$value'")
    else Right(())
  }
}

/**
  * One authoritative elaboration-time binding for a native module contract.
  *
  * These bindings are part of the instantiated contract rather than a free-form
  * label attached by a composition graph. The instance registry therefore can
  * prove that, for example, an `ieee-binary16` contract was not mislabeled as
  * `ieee-binary32` merely because both share the same stable module identity.
  */
final case class ElaborationParameterBinding(name: String, value: String) {
  CanonicalParameterBinding.validate(name, value).left.foreach { message =>
    throw new IllegalArgumentException(message)
  }
}

object ElaborationParameterBinding {
  /** Builds a unique, lexicographically sorted canonical binding vector. */
  def canonical(
      bindings: (String, String)*
  ): Vector[ElaborationParameterBinding] = {
    require(
      bindings.map(_._1).distinct.size == bindings.size,
      "elaboration parameters must have unique names"
    )
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      ElaborationParameterBinding(name, value)
    }
  }
}

/** One named numeric field in the exact physical order of a record payload. */
final case class NumericRecordField(name: String, format: ScalarFormat) {
  require(
    name != null && name.matches("[a-z][a-z0-9_]*"),
    s"numeric record field name '$name' must be lowercase snake_case"
  )
  require(format.isNumeric, s"numeric record field '$name' must use a numeric format")
}

/** Logical payload carried by a contributor-facing port. */
sealed trait PayloadType
object PayloadType {
  final case class Scalar(
      format: ScalarFormat,
      lanes: Int = 1,
      envelope: ScalarEnvelope = ScalarEnvelope.FramedSampleBeat
  ) extends PayloadType {
    require(lanes >= 1, "scalar lane count must be positive")
  }

  final case class Bytes(bytesPerBeat: Int, formatIdentity: Option[String] = None)
      extends PayloadType {
    require(bytesPerBeat >= 1, "byte lane count must be positive")
    require(
      formatIdentity.forall(ModuleIdentity.isCanonical),
      "byte format identity must be a canonical ID"
    )
  }

  final case class Bits(bitsPerBeat: Int, order: BitOrder) extends PayloadType {
    require(bitsPerBeat >= 1, "bit lane count must be positive")
  }

  final case class Block(element: ScalarFormat, maxElements: Int) extends PayloadType {
    require(maxElements >= 1, "block capacity must be positive")
  }

  /**
    * One scalar plus the canonical frame/block annotations emitted by the
    * block scheduler. `maxElements` is a semantic capacity: although the
    * physical BlockSample bundle has no sample array, directly connecting
    * producers and consumers configured for different maximum block sizes is
    * unsafe without an explicit bound adapter.
    */
  final case class BlockSample(element: ScalarFormat, maxElements: Int)
      extends PayloadType {
    require(maxElements >= 1, "annotated block-sample capacity must be positive")
  }

  /**
    * Bounded semantic record whose homogeneous elements retain an exact scalar
    * representation without requiring numeric interpretation.
    *
    * This is the representation-neutral counterpart of [[NumericBlockRecord]].
    * It is used by transforms such as zero-bitmap compaction that preserve every
    * stored bit pattern but distinguish one explicitly documented pattern. The
    * structured `element` field keeps IEEE, fixed-point, integer, bfloat, and
    * opaque identities machine-readable instead of flattening them into labels.
    */
  final case class ScalarBlockRecord(
      schemaIdentity: String,
      element: ScalarFormat,
      maxElements: Int,
      parameters: Vector[RecordParameterBinding] = Vector.empty
  ) extends PayloadType {
    require(
      ModuleIdentity.isCanonical(schemaIdentity),
      s"scalar block record schema identity '$schemaIdentity' is not canonical"
    )
    require(element != null, "scalar block record element cannot be null")
    require(maxElements >= 1, "scalar block record capacity must be positive")
    require(
      parameters.map(_.name).distinct.size == parameters.size,
      "scalar block record parameters must have unique names"
    )
    require(
      parameters.map(_.name) == parameters.map(_.name).sorted,
      "scalar block record parameters must be sorted lexicographically by name"
    )
  }

  /**
    * Bounded block of homogeneous numeric elements with an exact record meaning.
    *
    * The schema identity and sorted parameter bindings distinguish records that
    * happen to have the same physical element representation but carry different
    * algorithmic meaning. `maxElements` is a semantic capacity and therefore
    * requires an explicit block-size adapter when two endpoints differ.
    */
  final case class NumericBlockRecord(
      schemaIdentity: String,
      element: ScalarFormat,
      maxElements: Int,
      parameters: Vector[RecordParameterBinding] = Vector.empty
  ) extends PayloadType {
    require(
      ModuleIdentity.isCanonical(schemaIdentity),
      s"numeric block record schema identity '$schemaIdentity' is not canonical"
    )
    require(element.isNumeric, "numeric block record element must be numeric")
    require(maxElements >= 1, "numeric block record capacity must be positive")
    require(
      parameters.map(_.name).distinct.size == parameters.size,
      "numeric block record parameters must have unique names"
    )
    require(
      parameters.map(_.name) == parameters.map(_.name).sorted,
      "numeric block record parameters must be sorted lexicographically by name"
    )
  }

  final case class Record(
      schemaIdentity: String,
      parameters: Vector[RecordParameterBinding] = Vector.empty
  ) extends PayloadType {
    require(
      ModuleIdentity.isCanonical(schemaIdentity),
      s"record schema identity '$schemaIdentity' is not canonical"
    )
    require(
      parameters.map(_.name).distinct.size == parameters.size,
      "record parameters must have unique names"
    )
    require(
      parameters.map(_.name) == parameters.map(_.name).sorted,
      "record parameters must be sorted lexicographically by name"
    )
  }

  /**
    * Compound arithmetic payload with named, ordered numeric fields.
    *
    * Unlike [[Record]], this payload is accepted on numeric-transform data
    * ports. Field order, names, signedness, and widths are all part of type
    * compatibility, so a floating-point or differently sized request cannot
    * silently connect to an integer arithmetic primitive.
    */
  final case class NumericRecord(
      schemaIdentity: String,
      fields: Vector[NumericRecordField]
  ) extends PayloadType {
    require(
      ModuleIdentity.isCanonical(schemaIdentity),
      s"numeric record schema identity '$schemaIdentity' is not canonical"
    )
    require(fields.nonEmpty, "numeric record must expose at least one field")
    require(
      fields.map(_.name).distinct.size == fields.size,
      "numeric record field names must be unique"
    )
  }

  /**
    * Lane-aware compound numeric payload carried by one framed ready/valid beat.
    *
    * Active logical records occupy the contiguous lane prefix selected by an
    * implicit `nSamples` field. `frameStart` and `frameEnd` are also implicit.
    * Every inactive lane field is canonical zero, and lane position is
    * preserved. `frameFields` are repeated unchanged on every beat of a frame;
    * they describe shared values such as a block-scale exponent without
    * pretending that the value is independently replicated per sample.
    */
  final case class FramedNumericRecord(
      schemaIdentity: String,
      laneFields: Vector[NumericRecordField],
      lanes: Int,
      frameFields: Vector[NumericRecordField] = Vector.empty,
      parameters: Vector[RecordParameterBinding] = Vector.empty
  ) extends PayloadType {
    require(
      ModuleIdentity.isCanonical(schemaIdentity),
      s"framed numeric record schema identity '$schemaIdentity' is not canonical"
    )
    require(lanes >= 1, "framed numeric record lane count must be positive")
    require(laneFields.nonEmpty, "framed numeric record must expose lane fields")
    private val allFields = laneFields ++ frameFields
    require(
      allFields.map(_.name).distinct.size == allFields.size,
      "framed numeric record field names must be unique"
    )
    require(
      allFields.forall(field =>
        !Set("n_samples", "frame_start", "frame_end").contains(field.name)
      ),
      "framed numeric record fields cannot shadow the implicit frame envelope"
    )
    require(
      parameters.map(_.name).distinct.size == parameters.size,
      "framed numeric record parameters must have unique names"
    )
    require(
      parameters.map(_.name) == parameters.map(_.name).sorted,
      "framed numeric record parameters must be sorted lexicographically by name"
    )
  }

  /** Exact wrapper that lets every existing ModuleManifest enter the registry. */
  final case class Legacy(domain: StreamDomain) extends PayloadType
}

/** Transfer, framing, and ordering rules that are not implied by bit width. */
final case class PortSemantics(
    role: PortRole,
    transfer: TransferProtocol,
    boundary: BoundarySemantics,
    ordering: OrderingSemantics,
    optional: Boolean = false
)

final case class PortContract(
    name: String,
    direction: PortDirection,
    payload: PayloadType,
    semantics: PortSemantics,
    description: String
) {
  require(
    name != null && name.matches("[a-z][a-z0-9_]*"),
    s"port name '$name' must be lowercase snake_case"
  )
  require(description.nonEmpty, s"port '$name' requires a semantic description")
}

final case class LegacyManifestProvenance(
    name: String,
    version: Int,
    inverseName: Option[String]
)

/** Additive contributor-facing module contract; it does not become an RTL IO. */
final case class ModuleContract(
    identity: ModuleIdentity,
    displayName: String,
    schema: SchemaDescriptor,
    contractRevision: SchemaRevision,
    category: ModuleCategory,
    interfaceProfile: InterfaceProfile,
    ports: Vector[PortContract],
    stateScope: StateScope,
    stallBehavior: StallBehavior,
    correctness: CorrectnessClass,
    maxOutputPerInput: Option[Int],
    inverse: Option[ModuleIdentity],
    reuseScope: ReuseScope,
    elaborationParameters: Vector[ElaborationParameterBinding] = Vector.empty,
    legacy: Option[LegacyManifestProvenance] = None,
    numericOperationPolicy: Option[NumericOperationPolicy] = None
) {
  require(displayName.nonEmpty, "module display name cannot be empty")
  require(ports.nonEmpty, "module contract must expose at least one port")
  require(
    ports.groupBy(port => (port.direction, port.name)).forall(_._2.size == 1),
    "port names must be unique within each direction"
  )
  require(
    elaborationParameters.map(_.name).distinct.size == elaborationParameters.size,
    "elaboration parameters must have unique names"
  )
  require(
    elaborationParameters.map(_.name) == elaborationParameters.map(_.name).sorted,
    "elaboration parameters must be sorted lexicographically by name"
  )
  require(
    numericOperationPolicy != null && numericOperationPolicy.forall(_ != null),
    "numeric operation policy option cannot be null and cannot contain null"
  )
  private val usesNumericBlockRecords =
    ports.exists(_.payload.isInstanceOf[PayloadType.NumericBlockRecord])
  private val usesScalarBlockRecords =
    ports.exists(_.payload.isInstanceOf[PayloadType.ScalarBlockRecord])
  private val usesFramedNumericRecords =
    ports.exists(_.payload.isInstanceOf[PayloadType.FramedNumericRecord])
  private val supportsScalarBlockRecordRevision =
    schema.revision.major > ContractSchema.scalarBlockRecordsRevision.major ||
      (schema.revision.major == ContractSchema.scalarBlockRecordsRevision.major &&
        schema.revision.minor >= ContractSchema.scalarBlockRecordsRevision.minor)
  private val supportsNumericBlockRecordRevision =
    schema.revision.major > ContractSchema.numericBlockRecordsRevision.major ||
      (schema.revision.major == ContractSchema.numericBlockRecordsRevision.major &&
        schema.revision.minor >= ContractSchema.numericBlockRecordsRevision.minor)
  private val supportsNumericOperationPolicyRevision =
    schema.revision.major > ContractSchema.numericOperationPoliciesRevision.major ||
      (schema.revision.major == ContractSchema.numericOperationPoliciesRevision.major &&
        schema.revision.minor >= ContractSchema.numericOperationPoliciesRevision.minor)
  private val supportsNumericOperationPolicyApplicabilityRevision =
    schema.revision.major >
      ContractSchema.numericOperationPolicyApplicabilityRevision.major ||
      (schema.revision.major ==
        ContractSchema.numericOperationPolicyApplicabilityRevision.major &&
        schema.revision.minor >=
          ContractSchema.numericOperationPolicyApplicabilityRevision.minor)
  private val supportsFramedNumericRecordRevision =
    schema.revision.major > ContractSchema.framedNumericRecordsRevision.major ||
      (schema.revision.major == ContractSchema.framedNumericRecordsRevision.major &&
        schema.revision.minor >= ContractSchema.framedNumericRecordsRevision.minor)
  private val supportsNumericExactValueGuaranteeRevision =
    schema.revision.major > ContractSchema.numericExactValueGuaranteeRevision.major ||
      (schema.revision.major ==
        ContractSchema.numericExactValueGuaranteeRevision.major &&
        schema.revision.minor >=
          ContractSchema.numericExactValueGuaranteeRevision.minor)
  private val supportsScopedNumericSemanticsRevision =
    schema.revision.major > ContractSchema.scopedNumericSemanticsRevision.major ||
      (schema.revision.major ==
        ContractSchema.scopedNumericSemanticsRevision.major &&
        schema.revision.minor >=
          ContractSchema.scopedNumericSemanticsRevision.minor)
  require(
    !schema.capabilities.contains(
      ContractSchema.numericOperationPolicyApplicabilityCapability
    ) || supportsNumericOperationPolicyApplicabilityRevision,
    ContractSchema.numericOperationPolicyApplicabilityCapability +
      " requires schema revision 1.5 or later"
  )
  require(
    !schema.capabilities.contains(ContractSchema.scopedNumericSemanticsCapability) ||
      supportsScopedNumericSemanticsRevision,
    ContractSchema.scopedNumericSemanticsCapability +
      " requires schema revision 1.7 or later"
  )
  require(
    !usesNumericBlockRecords ||
      (supportsNumericBlockRecordRevision && schema.capabilities.contains(
        ContractSchema.numericBlockRecordsCapability
      )),
    "numeric block record payloads require schema revision 1.2 or later and " +
      ContractSchema.numericBlockRecordsCapability
  )
  require(
    !usesScalarBlockRecords ||
      (supportsScalarBlockRecordRevision && schema.capabilities.contains(
        ContractSchema.scalarBlockRecordsCapability
      )),
    "scalar block record payloads require schema revision 1.3 or later and " +
      ContractSchema.scalarBlockRecordsCapability
  )
  require(
    !usesFramedNumericRecords ||
      (supportsFramedNumericRecordRevision && schema.capabilities.contains(
        ContractSchema.framedNumericRecordsCapability
      )),
    "framed numeric record payloads require schema revision 1.6 or later and " +
      ContractSchema.framedNumericRecordsCapability
  )
  require(
    numericOperationPolicy.isEmpty ||
      (supportsNumericOperationPolicyRevision && schema.capabilities.contains(
        ContractSchema.numericOperationPoliciesCapability
      )),
    "numeric operation policies require schema revision 1.4 or later and " +
      ContractSchema.numericOperationPoliciesCapability
  )
  require(
    numericOperationPolicy.forall(policy =>
      !policy.usesApplicabilityEnforcement ||
        (supportsNumericOperationPolicyApplicabilityRevision &&
          schema.capabilities.contains(
            ContractSchema.numericOperationPolicyApplicabilityCapability
          ))
    ),
    "numeric policy applicability/enforcement requires schema revision 1.5 or later and " +
      ContractSchema.numericOperationPolicyApplicabilityCapability
  )
  require(
    numericOperationPolicy.forall(policy =>
      !policy.usesExactValueGuarantee ||
        (supportsNumericExactValueGuaranteeRevision &&
          schema.capabilities.contains(
            ContractSchema.numericExactValueGuaranteeCapability
          ))
    ),
    "numeric exact-value guarantees require schema revision 1.6 or later and " +
      ContractSchema.numericExactValueGuaranteeCapability
  )
  require(
    numericOperationPolicy.forall(policy =>
      !policy.usesScopedNumericSemantics ||
        (supportsScopedNumericSemanticsRevision &&
          schema.capabilities.contains(
            ContractSchema.scopedNumericSemanticsCapability
          ))
    ),
    "scoped numeric semantics require schema revision 1.7 or later and " +
      ContractSchema.scopedNumericSemanticsCapability
  )
  maxOutputPerInput.foreach(bound => require(bound >= 0, "output bound cannot be negative"))

  def inputs: Vector[PortContract] = ports.filter(_.direction == PortDirection.Input)
  def outputs: Vector[PortContract] = ports.filter(_.direction == PortDirection.Output)
}

sealed trait TypeCompatibility { def directlyConnectable: Boolean }
object TypeCompatibility {
  case object Direct extends TypeCompatibility {
    override val directlyConnectable: Boolean = true
  }
  final case class ExplicitAdapterRequired(reason: String) extends TypeCompatibility {
    require(reason.nonEmpty)
    override val directlyConnectable: Boolean = false
  }
  final case class Incompatible(reason: String) extends TypeCompatibility {
    require(reason.nonEmpty)
    override val directlyConnectable: Boolean = false
  }

  def payload(source: PayloadType, sink: PayloadType): TypeCompatibility = {
    if (source == sink) Direct
    else (source, sink) match {
      case (PayloadType.Scalar(_, _, sourceEnvelope),
            PayloadType.Scalar(_, _, sinkEnvelope)) if sourceEnvelope != sinkEnvelope =>
        ExplicitAdapterRequired(
          s"scalar-envelope adapter required: ${sourceEnvelope.id} to ${sinkEnvelope.id}"
        )
      case (PayloadType.Scalar(sourceFormat, sourceLanes, _),
            PayloadType.Scalar(sinkFormat, sinkLanes, _)) if sourceLanes == sinkLanes =>
        scalar(sourceFormat, sinkFormat)
      case (PayloadType.Scalar(_, sourceLanes, _),
            PayloadType.Scalar(_, sinkLanes, _)) =>
        ExplicitAdapterRequired(s"scalar lane adapter required: $sourceLanes to $sinkLanes")
      case (PayloadType.Block(sourceElement, sourceSize),
            PayloadType.Block(sinkElement, sinkSize)) if sourceSize == sinkSize =>
        scalar(sourceElement, sinkElement)
      case (PayloadType.Block(_, sourceSize), PayloadType.Block(_, sinkSize)) =>
        ExplicitAdapterRequired(s"block-size adapter required: $sourceSize to $sinkSize")
      case (PayloadType.BlockSample(sourceElement, sourceSize),
            PayloadType.BlockSample(sinkElement, sinkSize)) if sourceSize == sinkSize =>
        scalar(sourceElement, sinkElement)
      case (PayloadType.BlockSample(_, sourceSize),
            PayloadType.BlockSample(_, sinkSize)) =>
        ExplicitAdapterRequired(
          s"annotated block-capacity adapter required: $sourceSize to $sinkSize"
        )
      case (PayloadType.ScalarBlockRecord(sourceSchema, _, _, _),
            PayloadType.ScalarBlockRecord(sinkSchema, _, _, _))
          if sourceSchema != sinkSchema =>
        Incompatible(
          s"scalar block record schema mismatch: $sourceSchema to $sinkSchema"
        )
      case (PayloadType.ScalarBlockRecord(sourceSchema, _, _, sourceParameters),
            PayloadType.ScalarBlockRecord(_, _, _, sinkParameters))
          if sourceParameters != sinkParameters =>
        Incompatible(
          s"scalar block record parameter mismatch for $sourceSchema: " +
            s"$sourceParameters to $sinkParameters"
        )
      case (PayloadType.ScalarBlockRecord(sourceSchema, _, sourceSize, _),
            PayloadType.ScalarBlockRecord(_, _, sinkSize, _))
          if sourceSize != sinkSize =>
        ExplicitAdapterRequired(
          s"scalar block-size adapter required for $sourceSchema: " +
            s"$sourceSize to $sinkSize"
        )
      case (PayloadType.ScalarBlockRecord(_, sourceElement, _, _),
            PayloadType.ScalarBlockRecord(_, sinkElement, _, _)) =>
        scalar(sourceElement, sinkElement)
      case (PayloadType.NumericBlockRecord(sourceSchema, _, _, _),
            PayloadType.NumericBlockRecord(sinkSchema, _, _, _))
          if sourceSchema != sinkSchema =>
        Incompatible(
          s"numeric block record schema mismatch: $sourceSchema to $sinkSchema"
        )
      case (PayloadType.NumericBlockRecord(sourceSchema, _, _, sourceParameters),
            PayloadType.NumericBlockRecord(_, _, _, sinkParameters))
          if sourceParameters != sinkParameters =>
        Incompatible(
          s"numeric block record parameter mismatch for $sourceSchema: " +
            s"$sourceParameters to $sinkParameters"
        )
      case (PayloadType.NumericBlockRecord(sourceSchema, _, sourceSize, _),
            PayloadType.NumericBlockRecord(_, _, sinkSize, _))
          if sourceSize != sinkSize =>
        ExplicitAdapterRequired(
          s"numeric block-size adapter required for $sourceSchema: " +
            s"$sourceSize to $sinkSize"
        )
      case (PayloadType.NumericBlockRecord(_, sourceElement, _, _),
            PayloadType.NumericBlockRecord(_, sinkElement, _, _)) =>
        scalar(sourceElement, sinkElement)
      case (PayloadType.Bytes(_, sourceFormat),
            PayloadType.Bytes(_, sinkFormat)) if sourceFormat != sinkFormat =>
        Incompatible(
          s"encoded format mismatch: ${sourceFormat.getOrElse("unformatted")} to " +
            sinkFormat.getOrElse("unformatted")
        )
      case (PayloadType.Bytes(sourceBytes, _), PayloadType.Bytes(sinkBytes, _)) =>
        ExplicitAdapterRequired(s"byte-width adapter required: $sourceBytes to $sinkBytes")
      case (PayloadType.Bits(sourceBits, sourceOrder),
            PayloadType.Bits(sinkBits, sinkOrder)) =>
        ExplicitAdapterRequired(
          s"bitstream adapter required: $sourceBits/${sourceOrder.id} to " +
            s"$sinkBits/${sinkOrder.id}"
        )
      case (PayloadType.Record(sourceSchema, sourceParameters),
            PayloadType.Record(sinkSchema, sinkParameters)) if sourceSchema == sinkSchema =>
        Incompatible(
          s"record parameter mismatch for $sourceSchema: " +
            s"$sourceParameters to $sinkParameters"
        )
      case (PayloadType.Record(sourceSchema, _), PayloadType.Record(sinkSchema, _)) =>
        Incompatible(s"record schema mismatch: $sourceSchema to $sinkSchema")
      case (PayloadType.NumericRecord(sourceSchema, sourceFields),
            PayloadType.NumericRecord(sinkSchema, sinkFields))
          if sourceSchema == sinkSchema =>
        Incompatible(
          s"numeric record field mismatch for $sourceSchema: " +
            s"$sourceFields to $sinkFields"
        )
      case (PayloadType.NumericRecord(sourceSchema, _),
            PayloadType.NumericRecord(sinkSchema, _)) =>
        Incompatible(s"numeric record schema mismatch: $sourceSchema to $sinkSchema")
      case (PayloadType.FramedNumericRecord(sourceSchema, _, _, _, _),
            PayloadType.FramedNumericRecord(sinkSchema, _, _, _, _))
          if sourceSchema != sinkSchema =>
        Incompatible(
          s"framed numeric record schema mismatch: $sourceSchema to $sinkSchema"
        )
      case (PayloadType.FramedNumericRecord(sourceSchema, _, _, _, sourceParameters),
            PayloadType.FramedNumericRecord(_, _, _, _, sinkParameters))
          if sourceParameters != sinkParameters =>
        Incompatible(
          s"framed numeric record parameter mismatch for $sourceSchema: " +
            s"$sourceParameters to $sinkParameters"
        )
      case (PayloadType.FramedNumericRecord(sourceSchema, sourceLaneFields, _,
              sourceFrameFields, _),
            PayloadType.FramedNumericRecord(_, sinkLaneFields, _,
              sinkFrameFields, _))
          if sourceLaneFields != sinkLaneFields ||
            sourceFrameFields != sinkFrameFields =>
        Incompatible(
          s"framed numeric record field mismatch for $sourceSchema: " +
            s"lane=$sourceLaneFields/frame=$sourceFrameFields to " +
            s"lane=$sinkLaneFields/frame=$sinkFrameFields"
        )
      case (PayloadType.FramedNumericRecord(sourceSchema, _, sourceLanes, _, _),
            PayloadType.FramedNumericRecord(_, _, sinkLanes, _, _)) =>
        ExplicitAdapterRequired(
          s"framed numeric lane adapter required for $sourceSchema: " +
            s"$sourceLanes to $sinkLanes"
        )
      case (PayloadType.Legacy(sourceDomain), PayloadType.Legacy(sinkDomain)) =>
        Incompatible(s"legacy domains differ: $sourceDomain to $sinkDomain")
      case _ =>
        Incompatible(s"payload kinds differ: $source to $sink")
    }
  }

  def ports(source: PortContract, sink: PortContract): TypeCompatibility = {
    if (source.direction != PortDirection.Output || sink.direction != PortDirection.Input)
      Incompatible("a direct connection must run from an output to an input")
    else if (source.semantics.role != sink.semantics.role)
      Incompatible(
        s"port role mismatch: ${source.semantics.role.id} to ${sink.semantics.role.id}"
      )
    else {
      payload(source.payload, sink.payload) match {
        case Direct
            if source.semantics.transfer == sink.semantics.transfer &&
              source.semantics.boundary == sink.semantics.boundary &&
              source.semantics.ordering == sink.semantics.ordering => Direct
        case Direct =>
          ExplicitAdapterRequired(
            "transfer, boundary, or ordering semantics require an explicit adapter"
          )
        case other => other
      }
    }
  }

  private def scalar(source: ScalarFormat, sink: ScalarFormat): TypeCompatibility =
    ScalarCompatibility.compare(source, sink) match {
      case ScalarCompatibility.Direct => Direct
      case ScalarCompatibility.ExplicitBitCastRequired(reason) =>
        ExplicitAdapterRequired(reason)
      case ScalarCompatibility.ExplicitNumericConversionRequired(reason) =>
        ExplicitAdapterRequired(reason)
      case ScalarCompatibility.Incompatible(reason) => Incompatible(reason)
    }
}

/**
  * Wraps an existing ModuleManifest without changing it. Legacy StreamDomain
  * equality remains exact until an entry receives a native typed declaration.
  */
object LegacyManifestBridge {
  def wrap(
      manifest: ModuleManifest,
      identity: ModuleIdentity,
      category: ModuleCategory,
      interfaceProfile: InterfaceProfile,
      inverse: Option[ModuleIdentity] = None,
      portSemantics: Map[(PortDirection, String), PortSemantics] = Map.empty
  ): ModuleContract = {
    def boundaryFor(portName: String): BoundarySemantics = {
      if (portName == "cfg" || portName == "config") BoundarySemantics.Configuration
      else manifest.stateScope match {
        case StateScope.Block => BoundarySemantics.Block
        case StateScope.Frame | StateScope.HistoryWindow => BoundarySemantics.Frame
        case _ => BoundarySemantics.Beat
      }
    }

    def inputRole(name: String): PortRole =
      if (name == "cfg" || name == "config") PortRole.Configuration else PortRole.Data

    def outputRole(name: String): PortRole =
      if (name == "status" || name == "result") PortRole.Status else PortRole.Data

    val inputs = manifest.inputs.map { port =>
      PortContract(
        port.name,
        PortDirection.Input,
        PayloadType.Legacy(port.domain),
        portSemantics.getOrElse(
          (PortDirection.Input, port.name),
          PortSemantics(
            inputRole(port.name),
            TransferProtocol.ReadyValid,
            boundaryFor(port.name),
            OrderingSemantics.InOrder
          )
        ),
        s"legacy ${manifest.name} input '${port.name}'"
      )
    }
    val outputs = manifest.outputs.map { port =>
      PortContract(
        port.name,
        PortDirection.Output,
        PayloadType.Legacy(port.domain),
        portSemantics.getOrElse(
          (PortDirection.Output, port.name),
          PortSemantics(
            outputRole(port.name),
            TransferProtocol.ReadyValid,
            boundaryFor(port.name),
            OrderingSemantics.InOrder
          )
        ),
        s"legacy ${manifest.name} output '${port.name}'"
      )
    }

    ModuleContract(
      identity = identity,
      displayName = manifest.name,
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = category,
      interfaceProfile = interfaceProfile,
      ports = inputs ++ outputs,
      stateScope = manifest.stateScope,
      stallBehavior = manifest.stallBehavior,
      correctness = manifest.correctness,
      maxOutputPerInput = manifest.maxOutputPerInput,
      inverse = inverse,
      reuseScope = manifest.reuseScope,
      legacy = Some(LegacyManifestProvenance(
        manifest.name,
        manifest.version,
        manifest.inverse
      ))
    )
  }
}
