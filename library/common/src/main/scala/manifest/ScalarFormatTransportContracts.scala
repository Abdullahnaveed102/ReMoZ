/*
 * ReMoZ | manifest | ScalarFormatTransportContracts
 *
 * Native contracts for exact scalar-bit/little-endian interoperability.
 * - Methods: serializer, parser.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contracts for exact scalar-bit/little-endian interoperability. */
object ScalarFormatTransportContracts {
  val serializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.scalar-little-endian-serializer"
  )
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.scalar-little-endian-parser"
  )

  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )
  private val errorStatus = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ValidPulse,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )

  private def errorPort(description: String): PortContract = PortContract(
    name = "error",
    direction = PortDirection.Output,
    payload = PayloadType.Record("modularhwcomp.record.stream-status"),
    semantics = errorStatus,
    description = description
  )

  /**
    * Contract for one exact scalar representation serialized least-significant
    * byte first. The byte identity includes the scalar representation, so a
    * binary16 stream cannot be silently connected to a binary32 parser.
    */
  def serializer(format: ScalarFormat): ModuleContract = {
    val sampleBits = ScalarFormatLittleEndian.requireSupported(format)
    ModuleContract(
      identity = serializerIdentity,
      displayName = "Scalar-format little-endian serializer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Scalar(
            format,
            envelope = ScalarEnvelope.FramedSampleBeat
          ),
          semantics = frameData,
          description = s"exact ${format.canonicalName} stored-bit samples"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.Bytes(
            bytesPerBeat = 1,
            formatIdentity = Some(ScalarFormatLittleEndian.byteFormatIdentity(format))
          ),
          semantics = frameData,
          description = "one byte per transfer, least-significant byte first"
        ),
        errorPort("one-cycle invalid nSamples or frameStart sequencing error")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(sampleBits / 8),
      inverse = Some(parserIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> format.canonicalName,
        "lanes" -> "1"
      )
    )
  }

  /** Exact inverse contract for [[serializer]]. */
  def parser(format: ScalarFormat): ModuleContract = {
    ScalarFormatLittleEndian.requireSupported(format)
    ModuleContract(
      identity = parserIdentity,
      displayName = "Scalar-format little-endian parser",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Bytes(
            bytesPerBeat = 1,
            formatIdentity = Some(ScalarFormatLittleEndian.byteFormatIdentity(format))
          ),
          semantics = frameData,
          description = "one byte per transfer, least-significant byte first"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.Scalar(
            format,
            envelope = ScalarEnvelope.FramedSampleBeat
          ),
          semantics = frameData,
          description = s"exact reconstructed ${format.canonicalName} stored-bit samples"
        ),
        errorPort("one-cycle invalid nBytes, frameStart sequencing, or partial-sample frameEnd error")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(serializerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> format.canonicalName,
        "lanes" -> "1"
      )
    )
  }
}
