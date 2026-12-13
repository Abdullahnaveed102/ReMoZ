/*
 * ReMoZ | manifest | ScalarSampleBigEndianContracts
 *
 * Native contracts for width-only scalar SampleBeat/big-endian bytes.
 * - Methods: storedPattern, scalarPayload, bytePayload.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contracts for width-only scalar SampleBeat/big-endian bytes. */
object ScalarSampleBigEndianContracts {
  val serializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.scalar-sample-big-endian-serializer"
  )
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.scalar-sample-big-endian-parser"
  )

  private val supportedWidths = Set(8, 16, 32, 64)
  private val opaqueFormatId =
    "modularhwcomp.scalar.sample-bit-pattern"

  private def requireSupported(sampleBits: Int): Unit = require(
    supportedWidths.contains(sampleBits),
    s"big-endian scalar transport supports 8, 16, 32, or 64 bits, not $sampleBits"
  )

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

  def storedPattern(sampleBits: Int): ScalarFormat.Opaque = {
    requireSupported(sampleBits)
    ScalarFormat.Opaque(sampleBits, opaqueFormatId)
  }

  def scalarPayload(sampleBits: Int): PayloadType.Scalar =
    PayloadType.Scalar(
      storedPattern(sampleBits),
      lanes = 1,
      envelope = ScalarEnvelope.FramedSampleBeat
    )

  def bytePayload(sampleBits: Int): PayloadType.Bytes = {
    requireSupported(sampleBits)
    PayloadType.Bytes(
      bytesPerBeat = 1,
      formatIdentity = Some(
        s"modularhwcomp.format.scalar-sample-big-endian.bits-$sampleBits")
    )
  }

  private def parameters(
      sampleBits: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "byte-order" -> "most-significant-byte-first",
      "lanes" -> "1",
      "sample-bits" -> sampleBits.toString
    )

  def serializer(sampleBits: Int): ModuleContract = {
    requireSupported(sampleBits)
    val sampleBytes = sampleBits / 8
    ModuleContract(
      identity = serializerIdentity,
      displayName = s"Opaque $sampleBits-bit sample big-endian serializer",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          scalarPayload(sampleBits),
          frameData,
          "nonempty framed one-lane opaque stored patterns with nSamples one " +
            "and exact start/end sequencing"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          bytePayload(sampleBits),
          frameData,
          s"exactly $sampleBytes scalar bytes per accepted pattern, most-" +
            "significant byte first, nBytes one, and exact outer frame markers"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "next-cycle ProtocolViolation for an invalid lane count or frame " +
            "start; the affected pattern emits no byte and local state clears"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(sampleBytes),
      inverse = Some(parserIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(sampleBits),
      numericOperationPolicy = None
    )
  }

  def parser(sampleBits: Int): ModuleContract = {
    requireSupported(sampleBits)
    val sampleBytes = sampleBits / 8
    ModuleContract(
      identity = parserIdentity,
      displayName = s"Opaque $sampleBits-bit sample big-endian parser",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          bytePayload(sampleBits),
          frameData,
          s"nonempty scalar-byte frames grouped as exactly $sampleBytes most-" +
            "significant-first bytes per pattern; nBytes one and frameEnd only " +
            "on a complete pattern boundary"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          scalarPayload(sampleBits),
          frameData,
          "one exact one-lane opaque stored pattern per complete byte group " +
            "with original frame markers"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "next-cycle ProtocolViolation for bad width, markers, or partial-" +
            "pattern termination; the partial pattern is discarded"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(serializerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(sampleBits),
      numericOperationPolicy = None
    )
  }
}
