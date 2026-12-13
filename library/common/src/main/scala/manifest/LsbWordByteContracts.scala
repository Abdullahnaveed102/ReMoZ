/*
 * ReMoZ | manifest | LsbWordByteContracts
 * Native contracts for the fixed 64-bit LSB-word/scalar-byte storage boundary.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native contracts for the fixed 64-bit LSB-word/scalar-byte storage boundary.
  *
  * These adapters describe physical storage materialization, not an
  * unconditional logical-word round trip. Every accepted word occupies eight
  * little-endian bytes. The byte-to-word direction consequently reconstructs
  * every group with `validBits = 64`; an external format header or parser must
  * retain the authoritative logical length of a partial terminal word.
  */
object LsbWordByteContracts {
  val wordToByteIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.lsb-word-to-byte-stream"
  )
  val byteToWordIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.byte-stream-to-lsb-word"
  )

  /** Generic physical grammar shared with byte-width transport adapters. */
  val storageByteFormatIdentity =
    "modularhwcomp.format.lsb64-storage-word-bytes"

  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )
  private val frameError = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ValidPulse,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

  val storageBytes: PayloadType.Bytes = PayloadType.Bytes(
    bytesPerBeat = 1,
    formatIdentity = Some(storageByteFormatIdentity)
  )

  /**
    * Fixed LsbWordToByteStream contract.
    *
    * Invalid accepted words cause a next-cycle one-shot error and local frame
    * reset; already emitted bytes are not rolled back. Silence is not a
    * detectable truncation because this interface carries no length command or
    * timeout.
    */
  val wordToByte: ModuleContract = ModuleContract(
    identity = wordToByteIdentity,
    displayName = "Fixed 64-bit LSB word to scalar storage bytes",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = LsbReservoirContracts.bitWord(64),
        semantics = frameData,
        description =
          "nonempty framed 64-bit LSB words; only a terminal word may have " +
            "validBits below 64, unused high bits must be zero, and frameStart " +
            "must occur exactly when no frame is open"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = storageBytes,
        semantics = frameData,
        description =
          "exactly eight scalar bytes per word, least-significant byte first; " +
            "a partial terminal logical word is physically expanded with zero " +
            "high padding, start marks byte zero, and end marks byte seven"
      ),
      PortContract(
        name = "error",
        direction = PortDirection.Output,
        payload = errorPayload,
        semantics = frameError,
        description =
          "next-cycle one-shot MalformedStream for an invalid accepted word; " +
            "local state clears without retracting prior bytes and a fresh " +
            "frame may start during the pulse"
      )
    ),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(8),
    inverse = Some(byteToWordIdentity),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty
  )

  /**
    * Fixed ByteStreamToLsbWord contract.
    *
    * It is the exact physical inverse for legal byte frames whose length is a
    * positive multiple of eight. It intentionally cannot recover a terminal
    * logical valid-bit count erased by eight-byte storage materialization.
    */
  val byteToWord: ModuleContract = ModuleContract(
    identity = byteToWordIdentity,
    displayName = "Scalar storage bytes to fixed 64-bit LSB words",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = storageBytes,
        semantics = frameData,
        description =
          "nonempty scalar-byte frames with nBytes exactly one, frameStart " +
            "only on byte zero, frameEnd only on byte seven, and total length " +
            "a multiple of eight; silent truncation has no timeout"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = LsbReservoirContracts.bitWord(64),
        semantics = frameData,
        description =
          "one little-endian word for every eight accepted bytes, always with " +
            "validBits equal to 64; payload and markers are exact, but a " +
            "partial terminal logical count requires an external schedule"
      ),
      PortContract(
        name = "error",
        direction = PortDirection.Output,
        payload = errorPayload,
        semantics = frameError,
        description =
          "next-cycle one-shot MalformedStream for invalid nBytes or marker " +
            "placement; the partial group is discarded, prior complete words " +
            "remain visible, and a fresh frame may start during the pulse"
      )
    ),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(wordToByteIdentity),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty
  )
}
