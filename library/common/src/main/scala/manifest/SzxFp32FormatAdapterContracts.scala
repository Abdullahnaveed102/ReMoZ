/*
 * ReMoZ | manifest | SzxFp32FormatAdapterContracts
 *
 * Strict contracts for explicit SZx-to-generic fixed-field boundaries.
 * - Methods: state, leading, fragment.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/** Strict contracts for explicit SZx-to-generic fixed-field boundaries. */
object SzxFp32FormatAdapterContracts {
  val stateIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.szx.binary32-state-to-msb-field"
  )
  val leadingIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.szx.binary32-leading-to-msb-field"
  )
  val fragmentIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.szx.binary32-residual-symbol-to-fragment"
  )

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val addressedData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed,
    OrderingSemantics.InOrder
  )
  private val errorPulse = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

  private def checked(maxBlockSize: Int): Unit =
    require(maxBlockSize >= 1 && maxBlockSize <= 4096,
      "SZx format-adapter capacity must be in [1, 4096]")

  def state(maxBlockSize: Int): ModuleContract = {
    checked(maxBlockSize)
    ModuleContract(
      identity = stateIdentity,
      displayName = "SZx binary32 block state to generic MSB field",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          SzxFp32PrecisionSelectorContracts.resultPayload(maxBlockSize),
          blockData,
          "one valid successful precision summary per block in increasing " +
            "block-index order; constant summaries carry required_bits zero " +
            "and nonconstant summaries carry required_bits in [9,32]"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          MsbFixedFieldContracts.field(1),
          frameData,
          "one field per block: zero for constant and one for nonconstant; " +
            "frame_start is block_index zero and frame_end is last_block"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          errorPulse,
          "one ProtocolViolation pulse when a malformed family record is " +
            "consumed; that record produces no field"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "field-width" -> "1"
      ),
      numericOperationPolicy = None
    )
  }

  def leading(maxBlockSize: Int): ModuleContract = {
    checked(maxBlockSize)
    ModuleContract(
      identity = leadingIdentity,
      displayName = "SZx binary32 leading count to generic MSB field",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          SzxFp32ResidualEncoderContracts.resultPayload(maxBlockSize),
          addressedData,
          "one valid successful residual symbol for every position in a " +
            "nonconstant block; required/transmitted byte counts are consistent"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          MsbFixedFieldContracts.field(2),
          frameData,
          "the exact upstream two-bit leading-byte count; frame markers are " +
            "derived from position zero and position+1 equal to item_count"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          errorPulse,
          "one ProtocolViolation pulse when a malformed family record is " +
            "consumed; that record produces no field"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "field-width" -> "2"
      ),
      numericOperationPolicy = None
    )
  }

  def fragment(maxBlockSize: Int): ModuleContract = {
    checked(maxBlockSize)
    ModuleContract(
      identity = fragmentIdentity,
      displayName = "SZx binary32 residual symbol to reciprocal fragment",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          SzxFp32ResidualEncoderContracts.resultPayload(maxBlockSize),
          addressedData,
          "one valid successful upstream residual symbol with consistent " +
            "required, reused, and transmitted byte counts"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          SzxFp32ResidualDecoderContracts.fragmentPayload(maxBlockSize),
          addressedData,
          "the exact tag, position, counts, and transmitted stream bytes in " +
            "successive low lanes; all lanes at or above transmitted_bytes " +
            "are canonical zero"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          errorPulse,
          "one ProtocolViolation pulse when a malformed family record is " +
            "consumed; that record produces no fragment"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "byte-order" -> "upstream-szx-residual-order"
      ),
      numericOperationPolicy = None
    )
  }
}
