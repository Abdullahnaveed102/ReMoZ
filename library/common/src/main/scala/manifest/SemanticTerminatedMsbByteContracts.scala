/*
 * ReMoZ | manifest | SemanticTerminatedMsbByteContracts
 *
 * Native contract for a grammar-terminated MSB byte-to-bit boundary.
 * - Methods: byteCountConfig, contract.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Native contract for a grammar-terminated MSB byte-to-bit boundary. */
object SemanticTerminatedMsbByteContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.semantic-terminated-msb-byte-to-entropy-bit")

  val byteCountConfigSchema =
    "modularhwcomp.record.entropy-physical-byte-count-config"

  private val frameConfiguration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val bitSideband = PortSemantics(
    PortRole.Sideband, TransferProtocol.Combinational,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameError = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def countBits(maxInclusive: Int): Int =
    Integer.SIZE - Integer.numberOfLeadingZeros(maxInclusive)

  private def checked(maxBytes: Int, frameIdBits: Int): Int = {
    require(maxBytes >= 1,
      "semantic MSB adapter maxBytes must be positive")
    require(maxBytes <= (Int.MaxValue - 1) / 8,
      "semantic MSB adapter maxBytes exceeds its safe bit counter range")
    require(frameIdBits >= 1,
      "semantic MSB adapter frameIdBits must be positive")
    maxBytes * 8
  }

  def byteCountConfig(
      maxBytes: Int,
      frameIdBits: Int): PayloadType.Record = {
    checked(maxBytes, frameIdBits)
    PayloadType.Record(
      byteCountConfigSchema,
      Vector(
        RecordParameterBinding(
          "byte-count-bits", countBits(maxBytes).toString),
        RecordParameterBinding("fields", "frame-id-byte-count"),
        RecordParameterBinding("frame-id-bits", frameIdBits.toString),
        RecordParameterBinding("max-bytes", maxBytes.toString)))
  }

  def contract(
      maxBytes: Int,
      frameIdBits: Int = 16): ModuleContract = {
    val maxBits = checked(maxBytes, frameIdBits)
    ModuleContract(
      identity = identity,
      displayName = "Semantically terminated MSB byte-to-bit adapter",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          byteCountConfig(maxBytes, frameIdBits), frameConfiguration,
          "frame identity and exact nonzero physical byte count"),
        PortContract(
          "in", PortDirection.Input,
          MsbHuffmanContracts.entropyByteFrame(maxBytes), frameData,
          "one exactly counted scalar-byte frame with MSB-first payload bits"),
        PortContract(
          "logical_end", PortDirection.Input,
          PayloadType.Bits(1, BitOrder.LeastSignificantFirst), bitSideband,
          "same-cycle consumer decision for the current valid output bit; " +
            "stable with that bit during stalls"),
        PortContract(
          "out", PortDirection.Output,
          MsbHuffmanContracts.entropyBitFrame(maxBits), frameData,
          "MSB-first bits ending only on an accepted logical_end; the terminal " +
            "bit is withheld when physical placement or padding is malformed"),
        PortContract(
          "info", PortDirection.Output,
          MsbHuffmanContracts.entropyByteFrameInfo(maxBits, frameIdBits),
          frameMetadata,
          "independently backpressured frame identity, derived logical bit count, " +
            "and validated physical byte count"),
        PortContract(
          "error", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.stream-status"), frameError,
          "unsupported count, marker mismatch, nonzero terminal padding, early " +
            "logical termination, or physical exhaustion before logical end")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(8),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-bytes" -> maxBytes.toString))
  }
}
