/*
 * ReMoZ | manifest | Binary32OddLatticeFrameHeaderContracts
 *
 * Native schema-1.7 contracts for the paired 20-byte `BOL1` header boundaries.
 * - Methods: header, serializer, parser.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.7 contracts for the paired 20-byte `BOL1` header
  * boundaries.
  *
  * This pair freezes only the binary32 odd-lattice metadata boundary.  It is
  * not a complete compressed frame, and therefore makes no compression-ratio,
  * codec-throughput, reconstruction, or error-bound guarantee for sample data.
  */
object Binary32OddLatticeFrameHeaderContracts {
  val serializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-header-serializer"
  )
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-header-parser"
  )

  /** Frozen identity of the inline scalar-byte header-prefix grammar. */
  val formatIdentity: String =
    "modularhwcomp.format.binary32-odd-lattice.bol1"
  val headerRecordIdentity: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-header"
  val headerBytes: Int = 20

  private val frameHeader = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val framePulse = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val statusPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val completionPayload =
    PayloadType.Record("modularhwcomp.record.frame-completion")

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 64,
      "BOL1 header block capacity must be in [1, 64]"
    )
    maxBlockSize
  }

  private def blockSizeBits(maxBlockSize: Int): Int = {
    checkedCapacity(maxBlockSize)
    32 - Integer.numberOfLeadingZeros(maxBlockSize)
  }

  private def parameters(
      maxBlockSize: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> ScalarFormat.binary32.canonicalName,
      "header-bytes" -> headerBytes.toString,
      "max-block-size" -> checkedCapacity(maxBlockSize).toString
    )

  /** Typed command emitted by the parser and accepted by the serializer. */
  def header(maxBlockSize: Int = 64): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    PayloadType.Record(
      headerRecordIdentity,
      Vector(
        RecordParameterBinding("block-size-bits", blockSizeBits(maxBlockSize).toString),
        RecordParameterBinding("block-size-domain", s"one-through-$maxBlockSize"),
        RecordParameterBinding("error-bound-format", ScalarFormat.binary32.canonicalName),
        RecordParameterBinding(
          "error-bound-domain",
          "positive-finite-nonzero-normal-or-subnormal"
        ),
        RecordParameterBinding("field-00", s"block-size-uint${blockSizeBits(maxBlockSize)}"),
        RecordParameterBinding("field-01", "error-bound-binary32-stored-bits"),
        RecordParameterBinding("field-02", "source-item-count-uint64"),
        RecordParameterBinding("source-item-count-domain", "zero-through-block-size-times-two-to-32")
      ).sortBy(_.name)
    )
  }

  /** Exact scalar-byte type for the BOL1 frame prefix. */
  val bytes: PayloadType.Bytes = PayloadType.Bytes(
    bytesPerBeat = 1,
    formatIdentity = Some(formatIdentity)
  )

  def serializer(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = serializerIdentity,
      displayName = "Binary32 odd-lattice BOL1 header serializer",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          header(maxBlockSize),
          frameHeader,
          "one typed header command with blockSize in [1,maxBlockSize], " +
            "errorBoundBits encoding a positive finite nonzero IEEE binary32 " +
            "normal or subnormal; sourceItemCount zero is legal, and its UInt64 " +
            "value may be at most blockSize*2^32 so every block fits the UInt32 " +
            "blockIndex domain; an invalid accepted " +
            "command reports UnsupportedConfig and emits no byte"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          bytes,
          frameData,
          "exactly 20 scalar bytes for each accepted command: offsets 0..3 " +
            "are ASCII B,O,L,1; offset 4 is literal 32; offset 5 is blockSize; " +
            "offsets 6 and 7 are literal zero flags and reserved; offsets " +
            "8..11 are errorBoundBits u32 little-endian; offsets 12..19 are " +
            "sourceItemCount u64 little-endian; nBytes is one, only offset zero " +
            "asserts frameStart, and offset 19 asserts frameEnd if and only if " +
            "sourceItemCount is zero; a nonempty frame continues with block " +
            "payload bytes whose parent-owned final byte supplies frameEnd; the " +
            "presented byte plus markers remain stable under backpressure"
        ),
        PortContract(
          "done",
          PortDirection.Output,
          completionPayload,
          framePulse,
          "one-cycle completion pulse on acceptance of canonical byte 19 " +
            "regardless of whether its source-count-dependent frameEnd is high; " +
            "this is a serializer lifecycle indication, not a throughput claim"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          statusPayload,
          framePulse,
          "next-cycle one-shot UnsupportedConfig after an invalid input " +
            "handshake; no prefix of the rejected header is emitted"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(headerBytes),
      // A nonempty serializer transaction is only a frame prefix.  The
      // eventual inverse relation belongs to the complete parent codec that
      // inserts and consumes payload before the frame end.
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = parameters(maxBlockSize),
      numericOperationPolicy = None
    )
  }

  def parser(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = parserIdentity,
      displayName = "Binary32 odd-lattice BOL1 header parser",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          bytes,
          frameData,
          "one inline 20-byte frame prefix with nBytes equal to one, frameStart " +
            "only at offset zero, no frameEnd before offset 19, and frameEnd at " +
            "offset 19 if and only if the decoded sourceItemCount is zero; exact " +
            "BOL1 magic, literal binary32 width 32, zero flags and reserved " +
            "bytes, blockSize in [1,maxBlockSize], positive finite nonzero " +
            "binary32 errorBoundBits, sourceItemCount no greater than " +
            "blockSize*2^32, and little-endian multibyte fields"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          header(maxBlockSize),
          frameHeader,
          "one atomic stable backpressured typed header only after all 20 bytes " +
            "and every static, marker, capacity, and representation-domain check " +
            "succeed, including UInt32 blockIndex representability; " +
            "sourceItemCount zero remains legal; rejected bytes never " +
            "leak partial metadata"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          statusPayload,
          framePulse,
          "next-cycle one-shot MalformedStream on the first accepted invalid " +
            "field or marker; an early rejected frame is drained through its " +
            "eventual asserted frame-end marker, or a canonical fresh BOL1 start " +
            "transfer is retained as the next byte zero for resynchronization; " +
            "no decoded header is emitted from rejected bytes; for a nonempty " +
            "valid frame the parent redirects bytes following offset 19 to the " +
            "block parser"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      // Header-prefix pairing is not a complete frame inverse until the parent
      // codec owns payload routing and termination.
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = parameters(maxBlockSize),
      numericOperationPolicy = None
    )
  }
}
