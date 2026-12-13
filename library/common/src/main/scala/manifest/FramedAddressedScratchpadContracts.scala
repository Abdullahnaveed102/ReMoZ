/*
 * ReMoZ | manifest | FramedAddressedScratchpadContracts
 *
 * Native contract for fixed-extent reusable dependency scratchpad storage.
 * - Methods: writePayload, scratchpad, scratchpadBlockRam.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for fixed-extent reusable dependency scratchpad storage. */
object FramedAddressedScratchpadContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.storage.framed-addressed-scratchpad")

  private def addressBits(capacity: Int): Int =
    math.max(1, Integer.SIZE - Integer.numberOfLeadingZeros(capacity - 1))

  def writePayload(
      format: ScalarFormat,
      capacity: Int): PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      "modularhwcomp.record.addressed-scratchpad-write",
      Vector(
        NumericRecordField("address",
          ScalarFormat.UInt(addressBits(capacity))),
        NumericRecordField("data", format)))

  private def contract(
      format: ScalarFormat,
      capacity: Int,
      backend: String): ModuleContract = {
    require(format != null)
    require(capacity >= 2 && capacity <= 4096)
    val configuration = PortSemantics(
      PortRole.Configuration, TransferProtocol.ReadyValid,
      BoundarySemantics.Configuration, OrderingSemantics.InOrder)
    val frame = PortSemantics(
      PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Frame, OrderingSemantics.InOrder)
    val request = PortSemantics(
      PortRole.Metadata, TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
    val response = PortSemantics(
      PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed, OrderingSemantics.InOrder)
    val write = PortSemantics(
      PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
    val status = PortSemantics(
      PortRole.Status, TransferProtocol.ValidPulse,
      BoundarySemantics.Frame, OrderingSemantics.Unordered)
    val combinationalStatus = PortSemantics(
      PortRole.Status, TransferProtocol.Combinational,
      BoundarySemantics.Frame, OrderingSemantics.InOrder)
    val addressFormat = ScalarFormat.UInt(addressBits(capacity))
    ModuleContract(
      identity = identity,
      displayName = "Fixed-extent framed addressed scratchpad",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          PayloadType.Scalar(ScalarFormat.UInt(16),
            envelope = ScalarEnvelope.BareDecoupled),
          configuration,
          "one frame id opening exclusive ownership of an empty fixed-extent store"),
        PortContract(
          "load", PortDirection.Input,
          PayloadType.Scalar(format, 1, ScalarEnvelope.FramedSampleBeat),
          frame,
          s"exactly $capacity one-lane beats in natural address order with " +
            "canonical first/last frame markers"),
        PortContract(
          "read_request", PortDirection.Input,
          PayloadType.Scalar(addressFormat,
            envelope = ScalarEnvelope.BareDecoupled),
          request,
          "one explicit address; at most one request is outstanding and an " +
            "invalid address still receives canonical-zero response plus error"),
        PortContract(
          "read_response", PortDirection.Output,
          PayloadType.Scalar(format,
            envelope = ScalarEnvelope.BareDecoupled),
          response,
          "one retained stored pattern in accepted request order"),
        PortContract(
          "write", PortDirection.Input,
          writePayload(format, capacity), write,
          "one in-place update accepted only when all earlier reads have drained"),
        PortContract(
          "release", PortDirection.Input,
          PayloadType.Scalar(ScalarFormat.UInt(16),
            envelope = ScalarEnvelope.BareDecoupled),
          configuration,
          "the exact active frame id after all requested storage work drains"),
        PortContract(
          "error", PortDirection.Output,
          PayloadType.Bits(4, BitOrder.LeastSignificantFirst), status,
          "one ProtocolViolation pulse for malformed framing, invalid address, " +
            "or stale release; no error pulse qualifies stored data"),
        PortContract(
          "active", PortDirection.Output,
          PayloadType.Scalar(ScalarFormat.UInt(1),
            envelope = ScalarEnvelope.BareDecoupled),
          combinationalStatus,
          "high exactly while the fully loaded frame remains live")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "backend" -> backend,
        "capacity" -> capacity.toString,
        "format" -> format.canonicalName,
        "read-policy" -> "one-outstanding-read-before-write"))
  }

  def scratchpad(
      format: ScalarFormat,
      capacity: Int): ModuleContract =
    contract(format, capacity, "inferred-sync-read-mem")

  /** Same exact service with an explicit simple-dual-port block-RAM backend. */
  def scratchpadBlockRam(
      format: ScalarFormat,
      capacity: Int): ModuleContract =
    contract(format, capacity, "explicit-block-ram-1r1w")
}
