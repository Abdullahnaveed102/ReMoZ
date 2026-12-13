/*
 * ReMoZ | manifest | ContractCheckedConnect
 *
 * Module-owned witness for the exact semantic contract instantiated by one physical
 * child.
 * - Methods: nativeModuleContract, nativePhysicalFieldPaths, id.
 */

package modularhwcomp.manifest.registry

import chisel3.{ActualDirection, Data, PortOwnerIntrospection, UInt}
import chisel3.experimental.{BaseModule, DataMirror}
import chisel3.util.DecoupledIO
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity, PayloadType, PortContract, PortDirection, ScalarEnvelope, TypeCompatibility}
import modularhwcomp.protocol.{ByteBeat, CodeBeat, SampleBeat}

import scala.collection.mutable

/**
  * Module-owned witness for the exact semantic contract instantiated by one
  * physical child.
  *
  * The witness is deliberately attached to the Module object rather than
  * passed as another argument to `bindInput`/`bindOutput`. Implementations with
  * width-polymorphic hardware may select their semantic format in their
  * constructor, but the resulting exact contract must be immutable for the
  * lifetime of the elaborated instance.
  */
trait ContractBoundModule { this: BaseModule =>
  def nativeModuleContract: ModuleContract

  /**
    * Authoritative scalar/pulse field layout for native endpoints that are not
    * represented by one ready/valid Bundle.  The key is the contract endpoint
    * and the value is the complete, ordered set of child-IO paths owned by that
    * endpoint.  Modules with only ready/valid ports need not override it.
    */
  def nativePhysicalFieldPaths: Map[(PortDirection, String), Vector[String]] =
    Map.empty
}

/**
  * Machine-readable result of comparing one ready/valid RTL payload with its
  * declared semantic payload.
  *
  * `Verified` requires a complete registered layout: canonical scalar/byte/code
  * envelopes or the bounded record schemas used by the published examples.
  * Other records remain usable with explicit `SchemaUnavailable` evidence.
  */
sealed trait PhysicalPayloadShapeEvidence {
  def id: String
  def detail: String
  def verified: Boolean
}

object PhysicalPayloadShapeEvidence {
  final case class Verified(detail: String) extends PhysicalPayloadShapeEvidence {
    override val id: String = "verified"
    override val verified: Boolean = true
  }

  final case class SchemaUnavailable(detail: String)
      extends PhysicalPayloadShapeEvidence {
    require(detail != null && detail.nonEmpty,
      "unavailable physical payload schema requires a reason")
    override val id: String = "schema-unavailable"
    override val verified: Boolean = false
  }
}

/** Exact RTL-shape checks for public envelopes and registered record layouts. */
private[registry] object PhysicalPayloadShapeValidator {
  import PhysicalPayloadShapeEvidence._

  private def width(data: Data): Int = data.getWidth

  private def actual(data: Data): String =
    s"${data.getClass.getSimpleName}(width=${width(data)})"

  private def exactFields(data: chisel3.Record, expected: Set[String]): Boolean =
    data.elements.keySet == expected

  private def mismatch(expected: String, data: Data): Left[String, Nothing] =
    Left(s"expected $expected, observed ${actual(data)}")

  /**
    * Validate every field of a schema that the public protocol defines.
    * A Right(SchemaUnavailable) is an explicit evidence limitation, not a
    * successful structural check.
    */
  def validate(
      data: Data,
      payload: PayloadType,
      recordLayouts: PhysicalRecordLayoutRegistry = PhysicalRecordLayoutRegistry.empty
  ): Either[String, PhysicalPayloadShapeEvidence] = payload match {
    case PayloadType.Bytes(bytesPerBeat, _) =>
      data match {
        case beat: ByteBeat
            if beat.busBytes == bytesPerBeat &&
              exactFields(beat, Set("data", "nBytes", "frameStart", "frameEnd")) &&
              width(beat.data) == bytesPerBeat * 8 &&
              width(beat.nBytes) == chisel3.util.log2Ceil(bytesPerBeat + 1) &&
              width(beat.frameStart) == 1 && width(beat.frameEnd) == 1 =>
          Right(Verified(s"byte-beat(bytes-per-beat=$bytesPerBeat)"))
        case _ => mismatch(s"ByteBeat($bytesPerBeat) with data, nBytes, frameStart, frameEnd", data)
      }

    case PayloadType.Scalar(format, lanes, ScalarEnvelope.FramedSampleBeat) =>
      val sampleBits = format.storageBits
      data match {
        case beat: SampleBeat
            if beat.lanes == lanes && beat.sampleBits == sampleBits &&
              exactFields(beat, Set("samples", "nSamples", "frameStart", "frameEnd")) &&
              beat.samples.length == lanes &&
              beat.samples.forall(sample => width(sample) == sampleBits) &&
              width(beat.nSamples) == chisel3.util.log2Ceil(lanes + 1) &&
              width(beat.frameStart) == 1 && width(beat.frameEnd) == 1 =>
          Right(Verified(
            s"framed-sample-beat(lanes=$lanes,sample-bits=$sampleBits)"))
        case _ => mismatch(
          s"SampleBeat(lanes=$lanes,sampleBits=$sampleBits) with samples, nSamples, frameStart, frameEnd",
          data)
      }

    case PayloadType.Scalar(format, lanes, ScalarEnvelope.FramedCodeBeat) =>
      val codeBits = format.storageBits
      data match {
        case beat: CodeBeat
            if beat.lanes == lanes && beat.codeBits == codeBits &&
              exactFields(beat, Set("codes", "nCodes", "frameStart", "frameEnd")) &&
              beat.codes.length == lanes &&
              beat.codes.forall(code => width(code) == codeBits) &&
              width(beat.nCodes) == chisel3.util.log2Ceil(lanes + 1) &&
              width(beat.frameStart) == 1 && width(beat.frameEnd) == 1 =>
          Right(Verified(
            s"framed-code-beat(lanes=$lanes,code-bits=$codeBits)"))
        case _ => mismatch(
          s"CodeBeat(lanes=$lanes,codeBits=$codeBits) with codes, nCodes, frameStart, frameEnd",
          data)
      }

    case PayloadType.Scalar(format, lanes, ScalarEnvelope.BareDecoupled) =>
      val scalarBits = format.storageBits
      data match {
        case value: UInt if lanes == 1 && width(value) == scalarBits =>
          Right(Verified(s"bare-decoupled-uint(bits=$scalarBits)"))
        case _ if lanes != 1 =>
          Left(s"bare-decoupled scalar contract requires lanes=1, observed lanes=$lanes")
        case _ => mismatch(s"UInt($scalarBits.W) bare-decoupled scalar", data)
      }

    case PayloadType.Scalar(_, _, ScalarEnvelope.BareCombinational) =>
      Left("a bare-combinational scalar cannot be bound through a ready/valid port")

    case other => PhysicalRecordShapeValidator.validate(data, other, recordLayouts)
  }
}

/**
  * One ready/valid port after the ledger has verified its module owner,
  * physical direction, and declared contract endpoint.
  *
  * Construction is deliberately restricted to this registry package. A
  * checked connection therefore consumes an opaque binding instead of a raw
  * Chisel port plus separately supplied metadata.
  */
final class BoundReadyValidEndpoint[T <: Data] private[registry] (
    private[registry] val port: DecoupledIO[T],
    val endpoint: PhysicalEndpoint,
    val physicalPath: String,
    val physicalPayloadShape: PhysicalPayloadShapeEvidence,
    private[registry] val ledgerToken: AnyRef
)

/** One contract endpoint on one elaborated module instance. */
final case class PhysicalEndpoint(
    instance: ModuleInstanceIdentity,
    direction: PortDirection,
    portName: String
) {
  require(portName != null && portName.nonEmpty, "physical endpoint name cannot be empty")

  def display: String = s"${instance.instanceKey}.$portName"
}

/** Why a declared endpoint does not appear as a direct child-to-child wire. */
sealed trait EndpointDisposition {
  def id: String
  def reason: String
}

object EndpointDisposition {
  final case class Direct(edge: ModuleInstanceEdge) extends EndpointDisposition {
    override val id: String = "direct"
    override val reason: String =
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}"
  }

  final case class ParentOwned(reason: String) extends EndpointDisposition {
    require(reason != null && reason.nonEmpty, "parent-owned endpoint requires a reason")
    override val id: String = "parent-owned"
  }

  final case class ExternallyExposed(reason: String) extends EndpointDisposition {
    require(reason != null && reason.nonEmpty, "external endpoint requires a reason")
    override val id: String = "externally-exposed"
  }

  final case class Inapplicable(reason: String) extends EndpointDisposition {
    require(reason != null && reason.nonEmpty, "inapplicable endpoint requires a reason")
    override val id: String = "inapplicable"
  }
}

/** Sealed evidence that wiring and endpoint accounting came from one operation. */
final case class CheckedPhysicalConnectionGraph(
    graph: ModuleInstanceGraph,
    endpointDispositions: Map[PhysicalEndpoint, EndpointDisposition],
    physicalBindings: Map[PhysicalEndpoint, Vector[String]] = Map.empty,
    physicalPayloadShapes: Map[PhysicalEndpoint, PhysicalPayloadShapeEvidence] = Map.empty
) {
  val endpointCount: Int = endpointDispositions.size
  val directEndpointCount: Int = endpointDispositions.values.count {
    case _: EndpointDisposition.Direct => true
    case _ => false
  }
  val parentOwnedEndpointCount: Int = endpointDispositions.values.count {
    case _: EndpointDisposition.ParentOwned => true
    case _ => false
  }
  val externallyExposedEndpointCount: Int = endpointDispositions.values.count {
    case _: EndpointDisposition.ExternallyExposed => true
    case _ => false
  }
  val inapplicableEndpointCount: Int = endpointDispositions.values.count {
    case _: EndpointDisposition.Inapplicable => true
    case _ => false
  }
  val physicallyBoundEndpointCount: Int = physicalBindings.size
  val physicallyShapeVerifiedEndpointCount: Int =
    physicalPayloadShapes.values.count(_.verified)
  val physicalShapeUnavailableEndpointCount: Int =
    physicalPayloadShapes.values.count(!_.verified)

  require(physicalBindings.keySet.subsetOf(endpointDispositions.keySet),
    "physical bindings must refer only to accounted contract endpoints")
  require(physicalBindings.values.forall(paths =>
      paths.nonEmpty && paths.distinct.size == paths.size),
    "each physical endpoint binding requires nonempty unique child-IO paths")
  require(physicalPayloadShapes.keySet.subsetOf(physicalBindings.keySet),
    "physical payload-shape evidence must refer only to physically bound endpoints")
  private val directEndpoints = endpointDispositions.collect {
    case (endpoint, _: EndpointDisposition.Direct) => endpoint
  }.toSet
  require(directEndpoints.subsetOf(physicalPayloadShapes.keySet),
    "every direct ready/valid endpoint requires physical payload-shape evidence")
}

/**
  * Elaboration-time owner for physical ready/valid connections.
  *
  * A direct edge can only enter the ledger through [[connect]], which first
  * validates the two native contracts and then performs the Chisel `<>`
  * connection. Every other declared endpoint must receive an explicit
  * disposition before [[seal]]. This closes the gap between a separately
  * declared composition graph and the wires actually emitted by Chisel.
  */
final class ContractCheckedConnectionLedger(
    val identity: ModuleIdentity,
    val entries: Vector[ModuleInstanceEntry],
    val recordLayouts: PhysicalRecordLayoutRegistry = PhysicalRecordLayoutRegistry.empty,
    val requireVerifiedPayloadShapes: Boolean = false
) {
  require(identity != null, "physical connection graph identity cannot be null")
  require(entries != null && entries.nonEmpty,
    "physical connection graph requires at least one module instance")
  require(recordLayouts != null, "physical record layout registry cannot be null")

  private val entriesByIdentity = entries.map(entry => entry.identity -> entry).toMap
  require(entriesByIdentity.size == entries.size,
    "physical connection graph contains duplicate module instances")

  private val dispositions = mutable.LinkedHashMap.empty[
    PhysicalEndpoint, EndpointDisposition]
  private val edges = mutable.ArrayBuffer.empty[ModuleInstanceEdge]
  private val physicalBindings = mutable.LinkedHashMap.empty[
    PhysicalEndpoint, Vector[String]]
  private val physicalPayloadShapes = mutable.LinkedHashMap.empty[
    PhysicalEndpoint, PhysicalPayloadShapeEvidence]
  private var sealedGraph = false
  private val boundPhysicalPorts = new java.util.IdentityHashMap[
    DecoupledIO[_], PhysicalEndpoint]()
  private val boundPhysicalOwners = new java.util.IdentityHashMap[
    BaseModule, ModuleInstanceEntry]()
  private val boundPhysicalFields = new java.util.IdentityHashMap[
    Data, PhysicalEndpoint]()
  private val ledgerToken = new AnyRef

  private def ensureOpen(): Unit =
    require(!sealedGraph, "physical connection graph is already sealed")

  private def entryFor(entry: ModuleInstanceEntry): ModuleInstanceEntry = {
    require(entry != null, "physical connection entry cannot be null")
    entriesByIdentity.get(entry.identity) match {
      case Some(registered) if registered == entry => registered
      case _ => throw new IllegalArgumentException(
        s"instance ${entry.identity.instanceKey} does not belong to ${identity.value}")
    }
  }

  private def contractPort(
      entry: ModuleInstanceEntry,
      direction: PortDirection,
      portName: String
  ): PortContract = {
    val registered = entryFor(entry)
    registered.contract.ports.find(port =>
      port.direction == direction && port.name == portName
    ).getOrElse(throw new IllegalArgumentException(
      s"${registered.identity.instanceKey} has no ${direction.id} port named $portName"))
  }

  private def endpoint(
      entry: ModuleInstanceEntry,
      direction: PortDirection,
      portName: String
  ): PhysicalEndpoint = {
    contractPort(entry, direction, portName)
    PhysicalEndpoint(entry.identity, direction, portName)
  }

  private def record(
      endpoint: PhysicalEndpoint,
      disposition: EndpointDisposition
  ): Unit = {
    require(!dispositions.contains(endpoint),
      s"physical endpoint ${endpoint.display} is already accounted")
    dispositions += endpoint -> disposition
  }

  private def ownerContainsPort(
      owner: BaseModule,
      port: DecoupledIO[_]
  ): Boolean = {
    DataMirror.isIO(port) &&
      PortOwnerIntrospection.ownerOf(port).contains(owner)
  }

  private def canonicalPath(value: String): Vector[String] =
    value.split("\\.", -1).toVector.map(
      _.filter(_.isLetterOrDigit).toLowerCase)

  private def validateOwnerContract(
      owner: BaseModule with ContractBoundModule,
      registered: ModuleInstanceEntry,
      physicalEndpoint: PhysicalEndpoint
  ): Unit = {
    val ownedContract = owner.nativeModuleContract
    require(ownedContract != null,
      s"physical module for ${physicalEndpoint.display} returned a null native contract")
    require(ownedContract == registered.contract,
      s"physical module contract mismatch for ${physicalEndpoint.display}: " +
        s"owner declares ${ownedContract.identity} with parameters " +
        s"${ownedContract.elaborationParameters.mkString("[", ",", "]")}, " +
        s"registry expects ${registered.contract.identity} with parameters " +
        s"${registered.contract.elaborationParameters.mkString("[", ",", "]")}")

    val previousOwnerEntry = boundPhysicalOwners.get(owner)
    require(previousOwnerEntry == null || previousOwnerEntry == registered,
      s"physical module for ${physicalEndpoint.display} is already bound to " +
        s"${previousOwnerEntry.identity.instanceKey}")
    if (previousOwnerEntry == null)
      boundPhysicalOwners.put(owner, registered)
  }

  private def bind[T <: Data](
      owner: BaseModule with ContractBoundModule,
      port: DecoupledIO[T],
      entry: ModuleInstanceEntry,
      direction: PortDirection,
      portName: String,
      expectedPhysicalPath: String
  ): BoundReadyValidEndpoint[T] = {
    ensureOpen()
    require(owner != null && port != null,
      "physical module owner and ready/valid port cannot be null")
    val registered = entryFor(entry)
    val physicalEndpoint = endpoint(registered, direction, portName)
    require(ownerContainsPort(owner, port),
      s"physical port for ${physicalEndpoint.display} does not belong to the claimed module instance")

    validateOwnerContract(owner, registered, physicalEndpoint)

    val actualDataDirection = DataMirror.directionOf(port.valid)
    val expectedDataDirection = direction match {
      case PortDirection.Output => ActualDirection.Output
      case PortDirection.Input => ActualDirection.Input
    }
    require(actualDataDirection == expectedDataDirection,
      s"physical direction mismatch for ${physicalEndpoint.display}: " +
        s"valid is $actualDataDirection, expected $expectedDataDirection")

    // Contract names use snake_case while Chisel fields conventionally use
    // camelCase. Canonicalize each segment independently so `left.out` and
    // `right.out` can never alias merely because their leaf names match.
    require(expectedPhysicalPath != null &&
      expectedPhysicalPath.split("\\.", -1).forall(_.nonEmpty),
      s"physical path for ${physicalEndpoint.display} must contain nonempty segments")
    val physicalPath = PortOwnerIntrospection.relativePathOf(owner, port)
    require(canonicalPath(physicalPath) == canonicalPath(expectedPhysicalPath),
      s"physical port-path mismatch for ${physicalEndpoint.display}: " +
        s"bound child IO path is $physicalPath, expected $expectedPhysicalPath")

    val declaredPort = contractPort(registered, direction, portName)
    val payloadShape = PhysicalPayloadShapeValidator.validate(
      port.bits, declaredPort.payload, recordLayouts) match {
      case Right(evidence) => evidence
      case Left(reason) =>
        throw new IllegalArgumentException(
          s"physical payload shape mismatch for ${physicalEndpoint.display}: $reason")
    }
    require(!requireVerifiedPayloadShapes || payloadShape.verified,
      s"strict physical payload verification requires a registered layout for " +
        s"${physicalEndpoint.display}: ${payloadShape.detail}")

    val previous = boundPhysicalPorts.get(port)
    require(previous == null,
      s"physical port for ${physicalEndpoint.display} is already bound to ${previous.display}")
    boundPhysicalPorts.put(port, physicalEndpoint)
    new BoundReadyValidEndpoint(
      port, physicalEndpoint, physicalPath, payloadShape, ledgerToken)
  }

  /** Bind one child-module producer port to its declared output endpoint. */
  def bindOutput[T <: Data](
      owner: BaseModule with ContractBoundModule,
      port: DecoupledIO[T],
      entry: ModuleInstanceEntry,
      outputName: String
  ): BoundReadyValidEndpoint[T] =
    bind(owner, port, entry, PortDirection.Output, outputName, outputName)

  /** Bind a nested producer port using its exact child-IO-relative path. */
  def bindOutputAt[T <: Data](
      owner: BaseModule with ContractBoundModule,
      port: DecoupledIO[T],
      entry: ModuleInstanceEntry,
      outputName: String,
      physicalPath: String
  ): BoundReadyValidEndpoint[T] =
    bind(owner, port, entry, PortDirection.Output, outputName, physicalPath)

  /** Bind one child-module consumer port to its declared input endpoint. */
  def bindInput[T <: Data](
      owner: BaseModule with ContractBoundModule,
      port: DecoupledIO[T],
      entry: ModuleInstanceEntry,
      inputName: String
  ): BoundReadyValidEndpoint[T] =
    bind(owner, port, entry, PortDirection.Input, inputName, inputName)

  /** Bind a nested consumer port using its exact child-IO-relative path. */
  def bindInputAt[T <: Data](
      owner: BaseModule with ContractBoundModule,
      port: DecoupledIO[T],
      entry: ModuleInstanceEntry,
      inputName: String,
      physicalPath: String
  ): BoundReadyValidEndpoint[T] =
    bind(owner, port, entry, PortDirection.Input, inputName, physicalPath)

  /** Validate two owner-bound endpoints, wire them, and record the exact edge. */
  def connect[T <: Data](
      producer: BoundReadyValidEndpoint[T],
      consumer: BoundReadyValidEndpoint[T]
  ): Unit = {
    ensureOpen()
    require(producer != null && consumer != null,
      "bound physical endpoints cannot be null")
    require((producer.ledgerToken eq ledgerToken) &&
      (consumer.ledgerToken eq ledgerToken),
      "bound physical endpoints belong to a different connection ledger")
    require(producer.endpoint.direction == PortDirection.Output,
      s"${producer.endpoint.display} is not a producer output")
    require(consumer.endpoint.direction == PortDirection.Input,
      s"${consumer.endpoint.display} is not a consumer input")

    val producerEntry = entriesByIdentity(producer.endpoint.instance)
    val consumerEntry = entriesByIdentity(consumer.endpoint.instance)
    val outputName = producer.endpoint.portName
    val inputName = consumer.endpoint.portName
    val output = contractPort(producerEntry, PortDirection.Output, outputName)
    val input = contractPort(consumerEntry, PortDirection.Input, inputName)
    TypeCompatibility.ports(output, input) match {
      case TypeCompatibility.Direct =>
      case TypeCompatibility.ExplicitAdapterRequired(reason) =>
        throw new IllegalArgumentException(
          s"${producerEntry.identity.instanceKey}.$outputName -> " +
            s"${consumerEntry.identity.instanceKey}.$inputName requires an explicit adapter: $reason")
      case TypeCompatibility.Incompatible(reason) =>
        throw new IllegalArgumentException(
          s"${producerEntry.identity.instanceKey}.$outputName -> " +
            s"${consumerEntry.identity.instanceKey}.$inputName is incompatible: $reason")
    }

    val producerWidth = producer.port.bits.getWidth
    val consumerWidth = consumer.port.bits.getWidth
    require(producerWidth < 0 || consumerWidth < 0 || producerWidth == consumerWidth,
      s"physical payload width mismatch: $producerWidth to $consumerWidth")

    val edge = ModuleInstanceEdge(
      producerEntry.identity, outputName, consumerEntry.identity, inputName)
    record(producer.endpoint, EndpointDisposition.Direct(edge))
    record(consumer.endpoint, EndpointDisposition.Direct(edge))
    edges += edge
    physicalBindings += producer.endpoint -> Vector(producer.physicalPath)
    physicalBindings += consumer.endpoint -> Vector(consumer.physicalPath)
    physicalPayloadShapes += producer.endpoint -> producer.physicalPayloadShape
    physicalPayloadShapes += consumer.endpoint -> consumer.physicalPayloadShape
    consumer.port <> producer.port
  }

  private def account(
      entry: ModuleInstanceEntry,
      direction: PortDirection,
      portName: String,
      disposition: EndpointDisposition
  ): Unit = {
    ensureOpen()
    record(endpoint(entry, direction, portName), disposition)
  }

  def parentOwned(
      entry: ModuleInstanceEntry,
      direction: PortDirection,
      portName: String,
      reason: String
  ): Unit = account(
    entry, direction, portName, EndpointDisposition.ParentOwned(reason))

  /** Retain actual owner/path/shape evidence for a non-edge ready/valid port. */
  private def accountBound[T <: Data](
      bound: BoundReadyValidEndpoint[T], disposition: EndpointDisposition
  ): Unit = {
    ensureOpen()
    require(bound != null && (bound.ledgerToken eq ledgerToken),
      "bound physical endpoint belongs to a different connection ledger")
    // record() rejects direct-to-parent reclassification and duplicate use.
    record(bound.endpoint, disposition)
    physicalBindings += bound.endpoint -> Vector(bound.physicalPath)
    physicalPayloadShapes += bound.endpoint -> bound.physicalPayloadShape
  }

  /** The parent still supplies all control/wiring; this operation adds none. */
  def parentOwned[T <: Data](
      bound: BoundReadyValidEndpoint[T], reason: String
  ): Unit = accountBound(bound, EndpointDisposition.ParentOwned(reason))

  /** Account a physically verified port routed through the enclosing IO. */
  def externallyExposed[T <: Data](
      bound: BoundReadyValidEndpoint[T], reason: String
  ): Unit = accountBound(bound, EndpointDisposition.ExternallyExposed(reason))

  /**
    * Physically bind one parent-controlled contract endpoint to its complete
    * group of scalar child-IO fields, then account it as parent-owned.
    *
    * This is the pulse/request-response counterpart of `bindInput` and
    * `bindOutput`: the parent still performs the actual assignments, but the
    * evidence can no longer name an endpoint without proving the exact child
    * owner, native contract, physical direction and field paths. Every field
    * may belong to only one endpoint in this ledger.
    */
  def bindParentOwnedFields(
      owner: BaseModule with ContractBoundModule,
      entry: ModuleInstanceEntry,
      direction: PortDirection,
      portName: String,
      fields: Vector[(Data, String)],
      reason: String
  ): Unit = {
    ensureOpen()
    require(owner != null, "physical module owner cannot be null")
    require(fields != null && fields.nonEmpty,
      s"physical field group for $portName cannot be empty")
    require(reason != null && reason.nonEmpty,
      "parent-owned endpoint requires a reason")
    val registered = entryFor(entry)
    val physicalEndpoint = endpoint(registered, direction, portName)
    validateOwnerContract(owner, registered, physicalEndpoint)

    val declaredPaths = owner.nativePhysicalFieldPaths.getOrElse(
      direction -> portName,
      throw new IllegalArgumentException(
        s"${physicalEndpoint.display} has no authoritative native physical field layout"))
    require(declaredPaths.nonEmpty,
      s"authoritative physical field group for ${physicalEndpoint.display} cannot be empty")
    require(declaredPaths.forall(path =>
        path != null && path.split("\\.", -1).forall(_.nonEmpty)),
      s"authoritative physical field group for ${physicalEndpoint.display} contains an invalid path")
    require(declaredPaths.map(canonicalPath).distinct.size == declaredPaths.size,
      s"authoritative physical field group for ${physicalEndpoint.display} contains duplicate paths")

    val requestedPaths = fields.map(_._2)
    require(requestedPaths.forall(path =>
        path != null && path.split("\\.", -1).forall(_.nonEmpty)),
      s"physical path for ${physicalEndpoint.display} must contain nonempty segments")
    require(requestedPaths.map(canonicalPath) == declaredPaths.map(canonicalPath),
      s"physical field-group mismatch for ${physicalEndpoint.display}: " +
        s"bound paths [${requestedPaths.mkString(",")}] do not exactly match " +
        s"authoritative paths [${declaredPaths.mkString(",")}]")

    val expectedDirection = direction match {
      case PortDirection.Output => ActualDirection.Output
      case PortDirection.Input => ActualDirection.Input
    }
    val paths = fields.map { case (field, expectedPath) =>
      require(field != null,
        s"physical field for ${physicalEndpoint.display} cannot be null")
      require(DataMirror.isIO(field) &&
          PortOwnerIntrospection.ownerOf(field).contains(owner),
        s"physical field for ${physicalEndpoint.display} does not belong to the claimed module instance")
      val actualDirection = DataMirror.directionOf(field)
      require(actualDirection == expectedDirection,
        s"physical direction mismatch for ${physicalEndpoint.display}: " +
          s"field is $actualDirection, expected $expectedDirection")
      val actualPath = PortOwnerIntrospection.relativePathOf(owner, field)
      require(canonicalPath(actualPath) == canonicalPath(expectedPath),
        s"physical field-path mismatch for ${physicalEndpoint.display}: " +
          s"bound child IO path is $actualPath, expected $expectedPath")
      val previous = boundPhysicalFields.get(field)
      require(previous == null,
        s"physical field for ${physicalEndpoint.display} is already bound to ${previous.display}")
      boundPhysicalFields.put(field, physicalEndpoint)
      actualPath
    }
    require(paths.distinct.size == paths.size,
      s"physical field group for ${physicalEndpoint.display} contains duplicate paths")
    record(physicalEndpoint, EndpointDisposition.ParentOwned(reason))
    physicalBindings += physicalEndpoint -> paths
  }

  def externallyExposed(
      entry: ModuleInstanceEntry,
      direction: PortDirection,
      portName: String,
      reason: String
  ): Unit = account(
    entry, direction, portName, EndpointDisposition.ExternallyExposed(reason))

  def inapplicable(
      entry: ModuleInstanceEntry,
      direction: PortDirection,
      portName: String,
      reason: String
  ): Unit = account(
    entry, direction, portName, EndpointDisposition.Inapplicable(reason))

  /** Account every still-unclaimed endpoint of one instance explicitly. */
  def parentOwnRemaining(entry: ModuleInstanceEntry, reason: String): Unit = {
    ensureOpen()
    val registered = entryFor(entry)
    registered.contract.ports.foreach { port =>
      val key = PhysicalEndpoint(registered.identity, port.direction, port.name)
      if (!dispositions.contains(key))
        record(key, EndpointDisposition.ParentOwned(reason))
    }
  }

  /**
    * Validate graph structure and require complete endpoint accounting.
    * Optional contract ports are not silently ignored; callers must mark them
    * inapplicable when a selected implementation does not use them.
    */
  def seal(): CheckedPhysicalConnectionGraph = {
    ensureOpen()
    val declared = entries.flatMap(entry => entry.contract.ports.map(port =>
      PhysicalEndpoint(entry.identity, port.direction, port.name))).toSet
    val missing = (declared -- dispositions.keySet).toVector.sortBy(endpoint =>
      (endpoint.instance.instanceKey, endpoint.direction.id, endpoint.portName))
    require(missing.isEmpty,
      "unaccounted physical contract endpoints: " +
        missing.map(_.display).mkString(", "))
    require(dispositions.keySet.toSet == declared,
      "physical endpoint ledger contains endpoints outside its contracts")

    val graph = ModuleInstanceGraph.build(identity, entries, edges.toVector).fold(
      issues => throw new IllegalArgumentException(
        issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      builtGraph => builtGraph)
    sealedGraph = true
    CheckedPhysicalConnectionGraph(
      graph,
      dispositions.toMap,
      physicalBindings.toMap,
      physicalPayloadShapes.toMap)
  }
}
