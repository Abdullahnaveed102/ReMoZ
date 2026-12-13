/*
 * ReMoZ | manifest | ScalarSampleTransportContracts
 *
 * Native contracts for the width-only scalar-sample/little-endian boundary.
 * - Methods: storedPattern, byteFormatIdentity, scalarPayload.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the width-only scalar-sample/little-endian boundary.
  *
  * The underlying RTL is deliberately untyped: it receives only `sampleBits`
  * and never interprets a stored pattern as an integer, floating-point value,
  * or fixed-point value. These contracts therefore expose an opaque scalar
  * representation. Applications that need numeric representation identity
  * must use `ScalarFormatTransportContracts` or an explicit bit-cast boundary.
  */
object ScalarSampleTransportContracts {
  val serializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.scalar-sample-little-endian-serializer"
  )
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.scalar-sample-little-endian-parser"
  )

  private val supportedWidths = Set(8, 16, 32)
  private val opaqueFormatId = "modularhwcomp.scalar.sample-bit-pattern"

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

  private def requireSupported(sampleBits: Int): Unit = require(
    supportedWidths.contains(sampleBits),
    s"scalar-sample little-endian transport supports 8, 16, or 32 bits, not $sampleBits"
  )

  /** Opaque stored-pattern representation carried by the width-only RTL. */
  def storedPattern(sampleBits: Int): ScalarFormat.Opaque = {
    requireSupported(sampleBits)
    ScalarFormat.Opaque(sampleBits, opaqueFormatId)
  }

  /** Width-specific byte grammar; equal bus widths do not erase grouping. */
  def byteFormatIdentity(sampleBits: Int): String = {
    requireSupported(sampleBits)
    s"modularhwcomp.format.scalar-sample-little-endian.bits-$sampleBits"
  }

  def scalarPayload(sampleBits: Int): PayloadType.Scalar = PayloadType.Scalar(
    storedPattern(sampleBits),
    lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat
  )

  def bytePayload(sampleBits: Int): PayloadType.Bytes = PayloadType.Bytes(
    bytesPerBeat = 1,
    formatIdentity = Some(byteFormatIdentity(sampleBits))
  )

  private def parameters(sampleBits: Int): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "lanes" -> "1",
      "sample-bits" -> sampleBits.toString
    )

  /** Exact serialization of one opaque pattern into 1, 2, or 4 bytes. */
  def serializer(sampleBits: Int): ModuleContract = {
    requireSupported(sampleBits)
    val sampleBytes = sampleBits / 8
    ModuleContract(
      identity = serializerIdentity,
      displayName = s"Opaque $sampleBits-bit sample little-endian serializer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = scalarPayload(sampleBits),
          semantics = frameData,
          description =
            s"nonempty framed one-lane opaque $sampleBits-bit stored patterns; " +
              "nSamples is exactly one and frameStart occurs exactly when no " +
              "frame is open; silence has no truncation timeout"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = bytePayload(sampleBits),
          semantics = frameData,
          description =
            s"exactly $sampleBytes scalar byte(s) per accepted pattern, " +
              "least-significant byte first and nBytes exactly one; frameStart " +
              "marks only the first byte of the frame and frameEnd only the " +
              "final byte of the terminal sample"
        ),
        PortContract(
          name = "error",
          direction = PortDirection.Output,
          payload = errorPayload,
          semantics = frameError,
          description =
            "next-cycle one-cycle ProtocolViolation for accepted nSamples zero " +
              "or invalid frameStart sequencing; the malformed sample emits no " +
              "bytes, local frame state resets without retracting prior bytes, " +
              "and a fresh frame may start during the pulse"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(sampleBytes),
      inverse = Some(parserIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(sampleBits)
    )
  }

  /** Exact reconstruction of one opaque pattern from each complete byte group. */
  def parser(sampleBits: Int): ModuleContract = {
    requireSupported(sampleBits)
    val sampleBytes = sampleBits / 8
    ModuleContract(
      identity = parserIdentity,
      displayName = s"Opaque $sampleBits-bit sample little-endian parser",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = bytePayload(sampleBits),
          semantics = frameData,
          description =
            s"nonempty scalar-byte frames grouped as exactly $sampleBytes " +
              "little-endian byte(s) per sample; nBytes is exactly one, " +
              "frameStart occurs only on the first byte, frameEnd occurs only " +
              "on a complete sample boundary, and silence has no truncation timeout"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = scalarPayload(sampleBits),
          semantics = frameData,
          description =
            s"one exact reconstructed one-lane opaque $sampleBits-bit stored " +
              "pattern per complete byte group with unchanged frame markers"
        ),
        PortContract(
          name = "error",
          direction = PortDirection.Output,
          payload = errorPayload,
          semantics = frameError,
          description =
            "next-cycle one-cycle ProtocolViolation for accepted nBytes zero, " +
              "invalid frameStart sequencing, or partial-sample frameEnd; the " +
              "partial sample is discarded, local state resets without " +
              "retracting prior complete samples, and a fresh frame may start " +
              "during the pulse"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(serializerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(sampleBits)
    )
  }
}
