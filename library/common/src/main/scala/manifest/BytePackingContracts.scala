/*
 * ReMoZ | manifest | BytePackingContracts
 *
 * Native typed contracts for the generic BytePacker/ByteUnpacker pair.
 * - Methods: packer, unpacker.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/** Native typed contracts for the generic BytePacker/ByteUnpacker pair. */
object BytePackingContracts {
  val packerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.byte-packer"
  )
  val unpackerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.byte-unpacker"
  )

  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )

  /**
    * Groups scalar bytes into low-lane `outBytes` beats.
    *
    * `formatIdentity` is propagated unchanged. This is important for an exact
    * format stream: the RTL changes transfer width only and does not erase or
    * reinterpret its byte grammar.
    */
  def packer(
      outBytes: Int,
      formatIdentity: Option[String] = None
  ): ModuleContract = {
    require(outBytes >= 1, "BytePacker outBytes must be positive")
    ModuleContract(
      identity = packerIdentity,
      displayName = "Byte packer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Bytes(1, formatIdentity),
          semantics = frameData,
          description = "one valid byte in lane zero"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.Bytes(outBytes, formatIdentity),
          semantics = frameData,
          description = "contiguous valid bytes in low lanes; final beat may be partial"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = Some(unpackerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> formatIdentity.getOrElse("unformatted"),
        "out-bytes" -> outBytes.toString
      )
    )
  }

  /** Exact transfer-width inverse of [[packer]]. */
  def unpacker(
      inBytes: Int,
      formatIdentity: Option[String] = None
  ): ModuleContract = {
    require(inBytes >= 1, "ByteUnpacker inBytes must be positive")
    ModuleContract(
      identity = unpackerIdentity,
      displayName = "Byte unpacker",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Bytes(inBytes, formatIdentity),
          semantics = frameData,
          description = "one or more contiguous valid bytes in low lanes"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.Bytes(1, formatIdentity),
          semantics = frameData,
          description = "one valid byte in lane zero"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(inBytes),
      inverse = Some(packerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> formatIdentity.getOrElse("unformatted"),
        "in-bytes" -> inBytes.toString
      )
    )
  }
}
