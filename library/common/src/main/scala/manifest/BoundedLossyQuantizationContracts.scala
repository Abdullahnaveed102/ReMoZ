/*
 * ReMoZ | manifest | BoundedLossyQuantizationContracts
 *
 * Native contracts for reusable unsigned bounded-lossy quantization stages.
 * - Methods: blockStepConfig, derivedAbsoluteErrorStepConfig, absoluteErrorConfig.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for reusable unsigned bounded-lossy quantization stages.
  *
  * The selected integer codecs use two intentionally distinct policies:
  *
  *   - SZx rounds minimum-relative offsets by a caller-supplied nonzero UInt32
  *     step and reconstructs with unsigned saturation.
  *   - QSM rounds zero-anchored samples with step 2E+1 and reconstructs a
  *     representative within configured absolute error E.
  *
  * Both policies reuse the same physical OffsetBlock and arithmetic cores, but
  * their config schemas, code/base meanings, rounding rules, and width-zero
  * policies remain explicit so composition tooling cannot silently mix them.
  * PEH predictor/escape records are deliberately outside these block profiles.
  */
object BoundedLossyQuantizationContracts {
  val parallelStepQuantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.parallel-iterative-block-step-quantizer"
  )
  val bankedStepDequantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.banked-block-step-dequantizer"
  )
  val unsignedMultiplierIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.pipelined-unsigned-multiplier-32"
  )
  val zeroAnchorQuantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.zero-anchor-block-quantizer"
  )
  val zeroAnchorDequantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.zero-anchor-block-dequantizer"
  )

  val blockStepConfigSchema =
    "modularhwcomp.record.unsigned-block-step-config"
  val derivedAbsoluteErrorStepConfigSchema =
    "modularhwcomp.record.derived-absolute-error-block-step-config"
  val absoluteErrorConfigSchema =
    "modularhwcomp.record.unsigned-absolute-error-config"
  val unsignedMultiplyRequestSchema =
    "modularhwcomp.record.unsigned-multiply-request-32"

  sealed trait CodeProfile {
    def id: String
    def codeMeaning: String
    def baseMeaning: String
    def bitWidthZeroPolicy: String
    def quantizationRounding: String
    def stepPolicy: String
    def reconstructionOverflow: String
    def errorBound: String
  }

  /** Selected SZx-style minimum-relative rounded-step representation. */
  case object RoundedBlockMinimumStep extends CodeProfile {
    override val id = "block-minimum-rounded-step"
    override val codeMeaning =
      ExactBlockBitPackingContracts.roundedStepIndexMeaning
    override val baseMeaning =
      ExactBlockBitPackingContracts.blockMinimumBaseMeaning
    override val bitWidthZeroPolicy = "constant-source-block"
    override val quantizationRounding = "nearest-ties-up"
    override val stepPolicy = "caller-nonzero-uint32"
    override val reconstructionOverflow = "unsigned-maximum-saturation"
    override val errorBound = "floor-step-half"
  }

  /** Selected QSM-style zero-anchor absolute-error representation. */
  case object ZeroAnchorAbsoluteErrorStep extends CodeProfile {
    override val id = "zero-anchor-absolute-error"
    override val codeMeaning =
      ExactBlockBitPackingContracts.zeroAnchorAbsoluteErrorIndexMeaning
    override val baseMeaning =
      ExactBlockBitPackingContracts.zeroAnchorBaseMeaning
    override val bitWidthZeroPolicy = "all-codes-zero"
    override val quantizationRounding = "nearest-odd-step"
    override val stepPolicy = "twice-error-plus-one"
    override val reconstructionOverflow = "unsigned-maximum-saturation"
    override val errorBound = "configured-absolute-error"
  }

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )
  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )
  private val frameConfig = PortSemantics(
    role = PortRole.Configuration,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Configuration,
    ordering = OrderingSemantics.InOrder
  )

  private def requireUnsigned(
      format: ScalarFormat,
      maxBlockSize: Int,
      parallelLanes: Int
  ): ScalarFormat.UInt = {
    require(format != null, "quantization sample format cannot be null")
    require(maxBlockSize >= 1, "maximum block size must be positive")
    require(parallelLanes >= 1, "parallel lane count must be positive")
    format match {
      case unsigned: ScalarFormat.UInt =>
        require(unsigned.bits <= 32,
          "bounded-lossy integer quantization supports at most 32 sample bits")
        unsigned
      case _ =>
        throw new IllegalArgumentException(
          s"bounded-lossy quantization requires UInt, not ${format.canonicalName}"
        )
    }
  }

  private def requireZeroAnchor(
      format: ScalarFormat,
      maxBlockSize: Int,
      parallelLanes: Int
  ): ScalarFormat.UInt = {
    val unsigned = requireUnsigned(format, maxBlockSize, parallelLanes)
    require(
      Set(8, 16, 32).contains(unsigned.bits),
      "zero-anchor quantization supports UInt8, UInt16, or UInt32"
    )
    require(maxBlockSize <= 255,
      "zero-anchor quantization block capacity cannot exceed 255")
    unsigned
  }

  def blockStepConfig: PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      blockStepConfigSchema,
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("quant_step", ScalarFormat.UInt(32))
      )
    )

  /**
    * Same physical fields as BlockStepConfig, but the schema records that a
    * controller derived quantStep=2E+1 from an already validated E.
    */
  def derivedAbsoluteErrorStepConfig: PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      derivedAbsoluteErrorStepConfigSchema,
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("quant_step", ScalarFormat.UInt(32))
      )
    )

  def absoluteErrorConfig: PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      absoluteErrorConfigSchema,
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("error_bound", ScalarFormat.UInt(32))
      )
    )

  def unsignedMultiplyRequest32: PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      unsignedMultiplyRequestSchema,
      Vector(
        NumericRecordField("operand_a", ScalarFormat.UInt(32)),
        NumericRecordField("operand_b", ScalarFormat.UInt(32))
      )
    )

  def codeBlock(
      format: ScalarFormat,
      maxBlockSize: Int,
      profile: CodeProfile
  ): PayloadType.NumericBlockRecord = {
    val unsigned = requireUnsigned(format, maxBlockSize, parallelLanes = 1)
    require(profile != null, "quantization code profile cannot be null")
    ExactBlockBitPackingContracts.codeBlock(
      unsigned,
      unsigned.bits,
      maxBlockSize,
      profile.codeMeaning,
      profile.baseMeaning
    )
  }

  private def commonParameters(
      format: ScalarFormat.UInt,
      maxBlockSize: Int,
      parallelLanes: Int,
      profile: CodeProfile,
      bitWidthZeroPolicy: String,
      extras: (String, String)*
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      (Vector(
        "base-meaning" -> profile.baseMeaning,
        "bit-width-zero-policy" -> bitWidthZeroPolicy,
        "code-meaning" -> profile.codeMeaning,
        "error-bound" -> profile.errorBound,
        "format" -> format.canonicalName,
        "max-block-size" -> maxBlockSize.toString,
        "parallel-lanes" -> parallelLanes.toString,
        "quantization-profile" -> profile.id,
        "quantization-rounding" -> profile.quantizationRounding,
        "reconstruction-overflow" -> profile.reconstructionOverflow,
        "step-policy" -> profile.stepPolicy
      ) ++ extras): _*
    )

  /**
    * Contract for ParallelIterativeBlockStepQuantizer.
    *
    * q=floor((sample-min+floor(step/2))/step), with a nonzero UInt32 step.
    * The output code lanes are always unsigned even though their source block
    * is separately identified as unsigned integer data.
    */
  def parallelIterativeBlockStepQuantizer(
      format: ScalarFormat,
      maxBlockSize: Int,
      parallelLanes: Int = 8,
      zeroWidthForAllZeroCodes: Boolean = false
  ): ModuleContract = {
    val unsigned = requireUnsigned(format, maxBlockSize, parallelLanes)
    val profile = RoundedBlockMinimumStep
    ModuleContract(
      identity = parallelStepQuantizerIdentity,
      displayName = "Parallel iterative unsigned block-step quantizer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, blockStepConfig, frameConfig,
          "frame-scoped nonzero UInt32 quantization step"
        ),
        PortContract(
          "in", PortDirection.Input,
          ExactBlockBitPackingContracts.minMaxBlock(unsigned, maxBlockSize),
          blockData,
          "unsigned samples with an exact ordered block minimum and maximum"
        ),
        PortContract(
          "out", PortDirection.Output,
          codeBlock(unsigned, maxBlockSize, profile),
          blockData,
          "minimum-relative unsigned indices rounded to the nearest step with ties upward"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound("floor(quantStep/2)"),
      maxOutputPerInput = Some(1),
      inverse = Some(bankedStepDequantizerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = commonParameters(
        unsigned,
        maxBlockSize,
        parallelLanes,
        profile,
        if (zeroWidthForAllZeroCodes) "all-codes-zero"
        else "constant-source-block",
        "zero-width-for-all-zero-codes" ->
          zeroWidthForAllZeroCodes.toString
      )
    )
  }

  /**
    * Contract for BankedBlockStepDequantizer.
    *
    * Each code reconstructs as min(base+code*step,unsignedMaximum). The QSM
    * profile expects a controller to supply the derived nonzero step 2E+1;
    * that control conversion is not hidden in a direct graph edge.
    */
  def bankedBlockStepDequantizer(
      format: ScalarFormat,
      maxBlockSize: Int,
      parallelLanes: Int = 8,
      profile: CodeProfile = RoundedBlockMinimumStep
  ): ModuleContract = {
    val unsigned = requireUnsigned(format, maxBlockSize, parallelLanes)
    require(
      profile == RoundedBlockMinimumStep ||
        profile == ZeroAnchorAbsoluteErrorStep,
      "banked step dequantizer supports only selected SZx or QSM integer profiles"
    )
    val configPayload =
      if (profile == RoundedBlockMinimumStep) blockStepConfig
      else derivedAbsoluteErrorStepConfig
    val inverse =
      if (profile == RoundedBlockMinimumStep)
        Some(parallelStepQuantizerIdentity)
      else None
    val bound =
      if (profile == RoundedBlockMinimumStep) "floor(quantStep/2)"
      else "E when quantStep=2E+1"

    ModuleContract(
      identity = bankedStepDequantizerIdentity,
      displayName = "Banked unsigned block-step dequantizer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, configPayload, frameConfig,
          if (profile == RoundedBlockMinimumStep)
            "frame-scoped nonzero UInt32 quantization step"
          else
            "frame-scoped nonzero UInt32 step already derived as 2E+1"
        ),
        PortContract(
          "in", PortDirection.Input,
          codeBlock(unsigned, maxBlockSize, profile),
          blockData,
          s"unsigned ${profile.codeMeaning} lanes with ${profile.baseMeaning} semantics"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.Block(unsigned, maxBlockSize),
          blockData,
          "unsigned representative samples after widened multiply, base addition, and saturation"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound(bound),
      maxOutputPerInput = Some(1),
      inverse = inverse,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = commonParameters(
        unsigned, maxBlockSize, parallelLanes, profile,
        profile.bitWidthZeroPolicy
      )
    )
  }

  /** Exact single-in-flight UInt32 x UInt32 -> UInt64 multiplier contract. */
  def pipelinedUnsignedMultiplier32(): ModuleContract =
    ModuleContract(
      identity = unsignedMultiplierIdentity,
      displayName = "Pipelined exact unsigned 32-bit multiplier",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, unsignedMultiplyRequest32, beatData,
          "one exact pair of unsigned 32-bit operands"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.Scalar(
            ScalarFormat.UInt(64),
            lanes = 1,
            envelope = ScalarEnvelope.BareDecoupled
          ),
          beatData,
          "the exact unsigned 64-bit product held until accepted"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive
    )

  /**
    * Contract for ZeroAnchorBlockQuantizer.
    *
    * For configured E, q=floor((sample+E)/(2E+1)); base is exactly zero and an
    * all-zero code block has canonical bit width zero. Its reciprocal wrapper
    * accepts the same E record and derives 2E+1 internally, so no implicit
    * cross-schema configuration edge is needed.
    */
  def zeroAnchorBlockQuantizer(
      format: ScalarFormat,
      maxBlockSize: Int,
      parallelLanes: Int = 8
  ): ModuleContract = {
    val unsigned = requireZeroAnchor(format, maxBlockSize, parallelLanes)
    val profile = ZeroAnchorAbsoluteErrorStep
    ModuleContract(
      identity = zeroAnchorQuantizerIdentity,
      displayName = "Zero-anchor unsigned absolute-error quantizer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, absoluteErrorConfig, frameConfig,
          "frame-scoped E with 1 <= E <= floor(unsignedMaximum/2)"
        ),
        PortContract(
          "in", PortDirection.Input,
          PayloadType.Block(unsigned, maxBlockSize),
          blockData,
          "bounded unsigned source samples with canonical frame/block metadata"
        ),
        PortContract(
          "out", PortDirection.Output,
          codeBlock(unsigned, maxBlockSize, profile),
          blockData,
          "zero-anchored UInt indices using step 2E+1 and zero width for all-zero codes"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound("E"),
      maxOutputPerInput = Some(1),
      inverse = Some(zeroAnchorDequantizerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = commonParameters(
        unsigned, maxBlockSize, parallelLanes, profile,
        profile.bitWidthZeroPolicy
      )
    )
  }

  /**
    * Contract for ZeroAnchorBlockDequantizer.
    *
    * The public configuration remains E. The wrapper validates E and derives
    * the child step 2E+1 internally before reconstructing min(q*step, UIntMax).
    * The <=E guarantee applies only to legal codes emitted by the matched
    * quantizer under the same frame and E.
    */
  def zeroAnchorBlockDequantizer(
      format: ScalarFormat,
      maxBlockSize: Int,
      parallelLanes: Int = 8
  ): ModuleContract = {
    val unsigned = requireZeroAnchor(format, maxBlockSize, parallelLanes)
    val profile = ZeroAnchorAbsoluteErrorStep
    ModuleContract(
      identity = zeroAnchorDequantizerIdentity,
      displayName = "Zero-anchor unsigned absolute-error dequantizer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, absoluteErrorConfig, frameConfig,
          "frame-scoped E; this wrapper validates E and internally derives step 2E+1"
        ),
        PortContract(
          "in", PortDirection.Input,
          codeBlock(unsigned, maxBlockSize, profile),
          blockData,
          "legal zero-anchor indices with base exactly zero and matching frame metadata"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.Block(unsigned, maxBlockSize),
          blockData,
          "selected unsigned representatives after widened multiplication and saturation"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound(
        "E for legal codes produced by the matched zero-anchor quantizer under the same frame/E"
      ),
      maxOutputPerInput = Some(1),
      inverse = Some(zeroAnchorQuantizerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = commonParameters(
        unsigned, maxBlockSize, parallelLanes, profile,
        profile.bitWidthZeroPolicy
      )
    )
  }
}

