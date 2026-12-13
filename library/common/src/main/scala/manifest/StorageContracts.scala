/*
 * ReMoZ | manifest | StorageContracts
 *
 * Native contracts for the library's reusable addressed and FIFO storage.
 * - Methods: addressedByteStore, prefetchedAddressedByteStore, synchronousByteStore.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the library's reusable addressed and FIFO storage.
  *
  * Storage is typed by the transaction it retains, not merely by the width of
  * its Chisel wires. Capacity, tags, scalar meaning, framing, and transfer
  * protocol therefore remain visible to the composition checker.
  */
object StorageContracts {
  val addressedByteStoreIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.addressed-byte-store"
  )
  val prefetchedAddressedByteStoreIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.prefetched-addressed-byte-store"
  )
  val synchronousByteStoreIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.synchronous-byte-store"
  )
  val synchronousScalarFifoIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.synchronous-scalar-fifo"
  )
  val explicitBlockRam1R1WIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.infrastructure.explicit-block-ram-1r1w"
  )

  val addressedByteWriteSchema: String =
    "modularhwcomp.record.addressed-byte-write"
  val addressedByteReadRequestSchema: String =
    "modularhwcomp.record.addressed-byte-read-request"
  val taggedByteReadRequestSchema: String =
    "modularhwcomp.record.tagged-byte-read-request"
  val taggedByteResponseSchema: String =
    "modularhwcomp.record.tagged-byte-response"
  val fifoOccupancySchema: String =
    "modularhwcomp.record.fifo-occupancy"

  private def addressBits(capacity: Int): Int =
    Integer.SIZE - Integer.numberOfLeadingZeros(capacity - 1)

  private def countBits(capacity: Int): Int =
    Integer.SIZE - Integer.numberOfLeadingZeros(capacity)

  private val addressedCombinationalMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.Combinational,
    BoundarySemantics.Addressed,
    OrderingSemantics.ExplicitAddress
  )

  private val addressedCombinationalSideband = PortSemantics(
    PortRole.Sideband,
    TransferProtocol.Combinational,
    BoundarySemantics.Addressed,
    OrderingSemantics.Unordered
  )

  private def addressedByteWrite(capacity: Int): PayloadType.Record =
    PayloadType.Record(
      addressedByteWriteSchema,
      Vector(
        RecordParameterBinding("address-bits", addressBits(capacity).toString),
        RecordParameterBinding("capacity-bytes", capacity.toString),
        RecordParameterBinding("data-bits", "8")
      )
    )

  private def addressedByteReadRequest(capacity: Int): PayloadType.Record =
    PayloadType.Record(
      addressedByteReadRequestSchema,
      Vector(
        RecordParameterBinding("address-bits", addressBits(capacity).toString),
        RecordParameterBinding("capacity-bytes", capacity.toString)
      )
    )

  private def taggedByteReadRequest(
      capacity: Int,
      tagBits: Int
  ): PayloadType.Record = PayloadType.Record(
    taggedByteReadRequestSchema,
    Vector(
      RecordParameterBinding("address-bits", addressBits(capacity).toString),
      RecordParameterBinding("capacity-bytes", capacity.toString),
      RecordParameterBinding("tag-bits", tagBits.toString)
    )
  )

  private def taggedByteResponse(tagBits: Int): PayloadType.Record =
    PayloadType.Record(
      taggedByteResponseSchema,
      Vector(
        RecordParameterBinding("data-bits", "8"),
        RecordParameterBinding("tag-bits", tagBits.toString)
      )
    )

  private def fifoOccupancy(entries: Int): PayloadType.Record =
    PayloadType.Record(
      fifoOccupancySchema,
      Vector(
        RecordParameterBinding("capacity-items", entries.toString),
        RecordParameterBinding("count-bits", countBits(entries).toString)
      )
    )

  private def profileFor(boundary: BoundarySemantics): InterfaceProfile =
    boundary match {
      case BoundarySemantics.Beat  => InterfaceProfile.BeatTransform
      case BoundarySemantics.Block => InterfaceProfile.BlockTransform
      case BoundarySemantics.Frame => InterfaceProfile.FrameTransform
      case other =>
        throw new IllegalArgumentException(
          "SynchronousScalarFifo does not implement the " + other.id +
            " boundary protocol"
        )
    }

  private def scopeFor(boundary: BoundarySemantics): StateScope =
    boundary match {
      case BoundarySemantics.Beat  => StateScope.Beat
      case BoundarySemantics.Block => StateScope.Block
      case BoundarySemantics.Frame => StateScope.Frame
      case other =>
        throw new IllegalArgumentException(
          "SynchronousScalarFifo does not implement the " + other.id +
            " state boundary"
        )
    }

  /**
    * Contract for the pulse-qualified byte array.
    *
    * Register storage responds in the request cycle; explicit block RAM
    * responds one cycle later. Clients must sample `readData` only while
    * `readValid` is high; each response pulse is irrevocable and cannot be
    * stalled. Contents are uninitialized and persist until overwritten;
    * same-address read/write in one cycle is outside the legal contract.
    */
  def addressedByteStore(
      depth: Int,
      useBlockRam: Boolean = false
  ): ModuleContract = {
    require(depth >= 2, "AddressedByteStore depth must be at least two")
    val writeSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val requestSemantics = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val responseSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Addressed,
      OrderingSemantics.InOrder
    )
    val latency = if (useBlockRam) "one cycle" else "the request cycle"

    ModuleContract(
      identity = addressedByteStoreIdentity,
      displayName = "Addressed byte store (" + depth + " bytes)",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          name = "write",
          direction = PortDirection.Input,
          payload = addressedByteWrite(depth),
          semantics = writeSemantics,
          description =
            "writeEnable qualifies one writeAddress/writeData transaction; " +
              "enabled addresses must be in range"
        ),
        PortContract(
          name = "read_request",
          direction = PortDirection.Input,
          payload = addressedByteReadRequest(depth),
          semantics = requestSemantics,
          description =
            "readEnable qualifies one in-range readAddress; a simultaneous " +
              "write must use a different address"
        ),
        PortContract(
          name = "read_response",
          direction = PortDirection.Output,
          payload = PayloadType.Bytes(1),
          semantics = responseSemantics,
          description =
            "readValid irrevocably qualifies exactly the most recently written " +
              "byte at the requested address in " + latency +
              "; unwritten storage has no defined value"
        )
      ),
      stateScope = StateScope.HistoryWindow,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "depth" -> depth.toString,
        "use-block-ram" -> useBlockRam.toString
      )
    )
  }

  /**
    * Exact held-lookup wrapper around an addressed byte store.
    *
    * A lookup address remains requested until its matching byte is visible;
    * the byte remains stable until `consume`. The optional sequential prefetch
    * is an invisible physical policy: it may reduce latency, but it cannot
    * change which exact addressed byte satisfies the public lookup.
    */
  def prefetchedAddressedByteStore(
      depth: Int,
      useBlockRam: Boolean = false,
      enableSequentialPrefetch: Boolean = true,
      forwardRamResponse: Boolean = false
  ): ModuleContract = {
    require(!forwardRamResponse || useBlockRam, "response forwarding requires block RAM")
    require(depth >= 2,
      "PrefetchedAddressedByteStore depth must be at least two")
    val writeSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val lookupSemantics = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.RequestResponse,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val responseSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.RequestResponse,
      BoundarySemantics.Addressed,
      OrderingSemantics.InOrder
    )

    ModuleContract(
      identity = prefetchedAddressedByteStoreIdentity,
      displayName = "Prefetched addressed byte store (" + depth + " bytes)",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          name = "write",
          direction = PortDirection.Input,
          payload = addressedByteWrite(depth),
          semantics = writeSemantics,
          description =
            "writeEnable qualifies one exact addressed byte during the retain phase; " +
              "a committed write supersedes every older cached or pending value for " +
              "that address before the next replay phase"
        ),
        PortContract(
          name = "lookup",
          direction = PortDirection.Input,
          payload = addressedByteReadRequest(depth),
          semantics = lookupSemantics,
          description =
            "lookupValid holds one exact in-range address until dataValid; " +
              "consume retires only that visible addressed byte"
        ),
        PortContract(
          name = "data",
          direction = PortDirection.Output,
          payload = PayloadType.Bytes(1),
          semantics = responseSemantics,
          description =
            "the exact byte for lookupAddress, held stable until consume; " +
              "speculative sequential cache entries are never externally visible"
        )
      ),
      stateScope = StateScope.HistoryWindow,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "depth" -> depth.toString,
        "enable-sequential-prefetch" -> enableSequentialPrefetch.toString,
        "use-block-ram" -> useBlockRam.toString
      ) ++ (if (forwardRamResponse)
        Vector(ElaborationParameterBinding("use-forwarded-response", "true"))
      else Vector.empty)
    )
  }

  // Keep the former JVM method descriptor for precompiled library clients.
  def prefetchedAddressedByteStore(n: Int, ram: Boolean, prefetch: Boolean): ModuleContract =
    prefetchedAddressedByteStore(n, ram, prefetch, false)

  /**
    * Contract for the tagged, synchronous, write-priority byte store.
    *
    * Accepted reads return exactly one unchanged tag and stored byte in request
    * order. Response credits permit up to `responseDepth` outstanding reads;
    * writes wait until all earlier responses drain and an asserted writer
    * blocks new reads. Memory contents are not initialized or frame-cleared.
    */
  def synchronousByteStore(
      maxBytes: Int = 8192,
      tagBits: Int = 2,
      responseDepth: Int = 3
  ): ModuleContract = {
    require(maxBytes >= 2, "SynchronousByteStore maxBytes must be at least two")
    require(tagBits >= 1, "SynchronousByteStore tagBits must be positive")
    require(
      responseDepth >= 2,
      "SynchronousByteStore responseDepth must be at least two"
    )
    val writeSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val requestSemantics = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val responseSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.InOrder
    )

    ModuleContract(
      identity = synchronousByteStoreIdentity,
      displayName = "Synchronous tagged byte store (" + maxBytes + " bytes)",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          name = "write",
          direction = PortDirection.Input,
          payload = addressedByteWrite(maxBytes),
          semantics = writeSemantics,
          description =
            "Decoupled addressed byte write with address less than maxBytes; " +
              "write-valid has arbitration priority"
        ),
        PortContract(
          name = "read",
          direction = PortDirection.Input,
          payload = taggedByteReadRequest(maxBytes, tagBits),
          semantics = requestSemantics,
          description =
            "Decoupled read of a previously written address less than maxBytes, " +
              "carrying an opaque correlation tag"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = taggedByteResponse(tagBits),
          semantics = responseSemantics,
          description =
            "exact stored byte and unchanged tag for each legal read, returned " +
              "in accepted-request order and held stable under backpressure"
        )
      ),
      stateScope = StateScope.HistoryWindow,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-bytes" -> maxBytes.toString,
        "response-depth" -> responseDepth.toString,
        "tag-bits" -> tagBits.toString
      )
    )
  }

  /**
    * Contract for a synchronous-memory FIFO carrying one exact scalar pattern.
    *
    * The RTL never interprets the stored bits, so integer, IEEE, bfloat,
    * fixed-point, and opaque formats share one implementation. Direct graph
    * wiring still requires the exact same ScalarFormat and boundary at both
    * ends; equal widths never imply an implicit numeric conversion or bit cast.
    */
  def synchronousScalarFifo(
      format: ScalarFormat,
      boundary: BoundarySemantics = BoundarySemantics.Beat,
      entries: Int,
      responseDepth: Int = 3,
      useExplicitBlockRam: Boolean = false
  ): ModuleContract = {
    require(format != null, "SynchronousScalarFifo format cannot be null")
    require(boundary != null, "SynchronousScalarFifo boundary cannot be null")
    require(entries >= 2, "SynchronousScalarFifo entries must be at least two")
    require(
      responseDepth >= 2,
      "SynchronousScalarFifo responseDepth must be at least two"
    )
    val dataSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      boundary,
      OrderingSemantics.InOrder
    )
    val countSemantics = PortSemantics(
      PortRole.Status,
      TransferProtocol.Combinational,
      boundary,
      OrderingSemantics.InOrder
    )
    val scalar = PayloadType.Scalar(
      format,
      lanes = 1,
      envelope = ScalarEnvelope.BareDecoupled
    )

    ModuleContract(
      identity = synchronousScalarFifoIdentity,
      displayName =
        "Synchronous scalar FIFO (" + entries + " x " +
          format.storageBits + " bits)",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = profileFor(boundary),
      ports = Vector(
        PortContract(
          name = "enq",
          direction = PortDirection.Input,
          payload = scalar,
          semantics = dataSemantics,
          description = "one exact stored scalar pattern accepted into the FIFO"
        ),
        PortContract(
          name = "deq",
          direction = PortDirection.Output,
          payload = scalar,
          semantics = dataSemantics,
          description =
            "the oldest stored scalar pattern, held stable under backpressure"
        ),
        PortContract(
          name = "count",
          direction = PortDirection.Output,
          payload = fifoOccupancy(entries),
          semantics = countSemantics,
          description =
            "exact logical occupancy including memory-pending and prefetched values"
        )
      ),
      stateScope = scopeFor(boundary),
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = Some(synchronousScalarFifoIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "boundary" -> boundary.id,
        "entries" -> entries.toString,
        "format" -> format.canonicalName,
        "response-depth" -> responseDepth.toString,
        "use-explicit-block-ram" -> useExplicitBlockRam.toString
      )
    )
  }

  /**
    * Native contract for the unbuffered, registered-read FPGA RAM primitive.
    *
    * This contract deliberately mirrors the six physical wrapper ports rather
    * than inventing a ready/valid response that the RTL does not provide.
    * `readEnable` samples an address at one edge and `readData` changes after
    * that edge; while disabled the last value remains visible. `writeEnable`
    * similarly qualifies one address/data pair. Unwritten locations and an
    * enabled same-address read/write collision are outside the legal domain.
    *
    * The stored scalar format is a semantic elaboration parameter. The memory
    * itself never interprets those bits, allowing the same RTL implementation
    * to retain integer, fixed-point, IEEE, bfloat, or opaque stored patterns.
    */
  def explicitBlockRam1R1W(
      depth: Int,
      format: ScalarFormat
  ): ModuleContract = {
    require(depth >= 2, "ExplicitBlockRam1R1W depth must be at least two")
    require(format != null, "ExplicitBlockRam1R1W format cannot be null")

    val address = PayloadType.Bits(
      addressBits(depth),
      BitOrder.LeastSignificantFirst
    )
    val enable = PayloadType.Bits(1, BitOrder.LeastSignificantFirst)
    val storedScalar = PayloadType.Scalar(
      format,
      lanes = 1,
      envelope = ScalarEnvelope.BareCombinational
    )
    val writeDataSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.Combinational,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val readDataSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.Combinational,
      BoundarySemantics.Addressed,
      OrderingSemantics.InOrder
    )

    ModuleContract(
      identity = explicitBlockRam1R1WIdentity,
      displayName =
        "Explicit block RAM 1R1W (" + depth + " x " +
          format.storageBits + " bits)",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          "read_enable",
          PortDirection.Input,
          enable,
          addressedCombinationalSideband,
          "high qualifies read_address at the next active edge; there is no " +
            "ready signal, response-valid signal, or retry"
        ),
        PortContract(
          "read_address",
          PortDirection.Input,
          address,
          addressedCombinationalMetadata,
          "sampled only with read_enable high and required to be less than depth"
        ),
        PortContract(
          "write_enable",
          PortDirection.Input,
          enable,
          addressedCombinationalSideband,
          "high commits write_address and write_data at the next active edge"
        ),
        PortContract(
          "write_address",
          PortDirection.Input,
          address,
          addressedCombinationalMetadata,
          "sampled only with write_enable high, required to be less than depth, " +
            "and required to differ from an enabled read address in the same cycle"
        ),
        PortContract(
          "write_data",
          PortDirection.Input,
          storedScalar,
          writeDataSemantics,
          "exact stored scalar bit pattern sampled with write_enable"
        ),
        PortContract(
          "read_data",
          PortDirection.Output,
          storedScalar,
          readDataSemantics,
          "registered scalar bit pattern for the preceding enabled read; the " +
            "value holds while read_enable is low and is undefined before a " +
            "legal read of a previously written address"
        )
      ),
      stateScope = StateScope.HistoryWindow,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "depth" -> depth.toString,
        "format" -> format.canonicalName
      )
    )
  }

}
