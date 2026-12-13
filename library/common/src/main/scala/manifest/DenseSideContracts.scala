/*
 * ReMoZ | manifest | DenseSideContracts
 *
 * Native contracts for the generic atomic dense/optional-side split and join pair.
 * - Methods: atomPayload, densePayload, sidePayload.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/** Native contracts for the generic atomic dense/optional-side split and join pair. */
object DenseSideContracts {
  val splitterIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.dense-side-splitter"
  )
  val joinerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.dense-side-joiner"
  )

  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )
  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )
  private val beatError = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ValidPulse,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  private def requireWidths(denseBits: Int, sideBits: Int): Unit = {
    require(denseBits >= 1, "DenseSide denseBits must be positive")
    require(sideBits >= 1, "DenseSide sideBits must be positive")
  }

  def atomPayload(denseBits: Int, sideBits: Int): PayloadType.Record = {
    requireWidths(denseBits, sideBits)
    PayloadType.Record(
      "modularhwcomp.record.dense-side-atom",
      Vector(
        RecordParameterBinding("dense-bits", denseBits.toString),
        RecordParameterBinding("side-bits", sideBits.toString)
      )
    )
  }

  def densePayload(denseBits: Int): PayloadType.Record = {
    require(denseBits >= 1, "DenseSide denseBits must be positive")
    PayloadType.Record(
      "modularhwcomp.record.dense-side-dense-beat",
      Vector(RecordParameterBinding("dense-bits", denseBits.toString))
    )
  }

  def sidePayload(sideBits: Int): PayloadType.Record = {
    require(sideBits >= 1, "DenseSide sideBits must be positive")
    PayloadType.Record(
      "modularhwcomp.record.dense-side-value",
      Vector(RecordParameterBinding("side-bits", sideBits.toString))
    )
  }

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

  /**
    * Splits one framed atom into an always-present framed dense beat and an
    * optional ordered side value. The side value has no physical frame marker;
    * its frame membership is defined by the corresponding dense escape.
    */
  def splitter(denseBits: Int, sideBits: Int): ModuleContract = {
    requireWidths(denseBits, sideBits)
    ModuleContract(
      identity = splitterIdentity,
      displayName = "Atomic dense/optional-side splitter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, atomPayload(denseBits, sideBits), frameData,
          "one canonical framed dense code with its optional ordered side value"
        ),
        PortContract(
          "dense", PortDirection.Output, densePayload(denseBits), frameData,
          "one framed dense code and the exact needs-side decision"
        ),
        PortContract(
          "side", PortDirection.Output, sidePayload(sideBits), beatData,
          "one ordered side value only when the corresponding dense beat requests it"
        ),
        PortContract(
          "error", PortDirection.Output, errorPayload, beatError,
          "one-cycle protocol-violation pulse for nonzero unused side data"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(2),
      inverse = Some(joinerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "dense-bits" -> denseBits.toString,
        "side-bits" -> sideBits.toString
      )
    )
  }

  /** Exact valid-input inverse of [[splitter]]. */
  def joiner(denseBits: Int, sideBits: Int): ModuleContract = {
    requireWidths(denseBits, sideBits)
    ModuleContract(
      identity = joinerIdentity,
      displayName = "Ordered dense/optional-side joiner",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "dense", PortDirection.Input, densePayload(denseBits), frameData,
          "one framed dense code and the exact needs-side decision"
        ),
        PortContract(
          "side", PortDirection.Input, sidePayload(sideBits), beatData,
          "ordered side values consumed only by side-requiring dense beats"
        ),
        PortContract(
          "out", PortDirection.Output, atomPayload(denseBits, sideBits), frameData,
          "the reconstructed canonical framed atom with zero unused side data"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(splitterIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "dense-bits" -> denseBits.toString,
        "side-bits" -> sideBits.toString
      )
    )
  }
}
