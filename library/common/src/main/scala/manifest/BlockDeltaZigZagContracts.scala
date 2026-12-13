/*
 * ReMoZ | manifest | BlockDeltaZigZagContracts
 *
 * Native typed contracts for restartable block-local delta and ZigZag coding.
 * - Methods: codeBlock, encoder, decoder.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native typed contracts for restartable block-local delta and ZigZag coding.
  *
  * The first active sample is retained as a block anchor, lane zero is the
  * canonical zero code, and later lanes encode adjacent differences. The
  * decoder accepts a wider set of valid records than the encoder emits, so
  * only the canonical encoder-to-decoder direction is an identity boundary.
  */
object BlockDeltaZigZagContracts {
  val encoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.block-delta-zigzag-encoder"
  )
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.block-delta-zigzag-decoder"
  )

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )
  private val blockError = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ValidPulse,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

  private def requireInteger(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ScalarFormat.IntegerFormat = {
    require(format != null, "block delta ZigZag sample format cannot be null")
    require(maxBlockSize >= 1,
      "block delta ZigZag maximum block size must be positive")
    format match {
      case integer: ScalarFormat.IntegerFormat
          if integer.storageBits >= 2 => integer
      case integer: ScalarFormat.IntegerFormat =>
        throw new IllegalArgumentException(
          s"block delta ZigZag requires at least two sample bits, not " +
            integer.canonicalName
        )
      case _ =>
        throw new IllegalArgumentException(
          s"block delta ZigZag requires UInt or SInt, not " +
            format.canonicalName
        )
    }
  }

  private def parameters(
      format: ScalarFormat.IntegerFormat,
      maxBlockSize: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> format.canonicalName,
      "max-block-size" -> maxBlockSize.toString
    )

  /** Exact fixed-width record emitted by the encoder and accepted by decoder. */
  def codeBlock(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.NumericBlockRecord = {
    val integer = requireInteger(format, maxBlockSize)
    ExactBlockBitPackingContracts.codeBlock(
      integer,
      integer.storageBits + 1,
      maxBlockSize,
      ExactBlockBitPackingContracts.blockDeltaZigZagMeaning,
      ExactBlockBitPackingContracts.blockAnchorBaseMeaning
    )
  }

  /** Contract for [[modularhwcomp.coding.BlockDeltaZigZagEncoder]]. */
  def encoder(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val integer = requireInteger(format, maxBlockSize)
    ModuleContract(
      identity = encoderIdentity,
      displayName = "Canonical block delta ZigZag encoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Block(integer, maxBlockSize),
          semantics = blockData,
          description =
            "bounded ordered UInt or SInt samples; itemCount in " +
              "[1,maxBlockSize] is an asserted caller precondition"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = codeBlock(integer, maxBlockSize),
          semantics = blockData,
          description =
            "canonical adjacent-delta ZigZag record: base retains active lane " +
              "zero with a zero high code bit, offset lane zero is zero, " +
              "bitWidth is the minimal OR-derived active-code width, inactive " +
              "code lanes are canonical zero, and the input tag is unchanged; " +
              "with continuously ready output the no-stall initiation interval " +
              "is itemCount + 1 cycles, a pending result blocks input, and " +
              "output retirement cannot accept a new block on the same edge"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(integer, maxBlockSize)
    )
  }

  /** Contract for [[modularhwcomp.coding.BlockDeltaZigZagDecoder]]. */
  def decoder(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val integer = requireInteger(format, maxBlockSize)
    val codeBits = integer.storageBits + 1
    ModuleContract(
      identity = decoderIdentity,
      displayName = "Checked block delta ZigZag decoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = codeBlock(integer, maxBlockSize),
          semantics = blockData,
          description =
            s"block-anchor adjacent-delta ZigZag record; itemCount in " +
              s"[1,maxBlockSize] and bitWidth <= codeBits ($codeBits) are asserted caller " +
              "preconditions; nonminimal bitWidth, active codes above the " +
              "declared bitWidth, and inactive code lanes are accepted, so " +
              "arbitrary accepted records are not a canonical reverse domain"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = PayloadType.Block(integer, maxBlockSize),
          semantics = blockData,
          description =
            "on success, the exact reconstructed UInt or SInt samples with the " +
              "input tag unchanged and inactive sample lanes canonical zero; " +
              "with continuously ready output the no-stall initiation interval " +
              "is itemCount + 1 cycles, a pending result blocks input, and " +
              "output retirement cannot accept a new block on the same edge"
        ),
        PortContract(
          name = "error",
          direction = PortDirection.Output,
          payload = errorPayload,
          semantics = blockError,
          description =
            "unbackpressured one-cycle MalformedStream pulse for a nonzero high " +
              "base bit, nonzero offset lane zero, or the first active " +
              "reconstruction outside the declared UInt or SInt range; failure " +
              "is atomic and publishes no output block, and a new input may be " +
              "accepted during the pulse, including an adjacent failure that " +
              "keeps valid high; asserted itemCount and bitWidth violations are " +
              "caller errors rather than recoverable status events"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(integer, maxBlockSize)
    )
  }
}
