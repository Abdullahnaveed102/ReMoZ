/*
 * ReMoZ | manifest | ExactBlockBitPackingContracts
 *
 * Native typed contracts for the exact minimum-offset block-packing path.
 * - Methods: minMaxBlock, analyzedBlock, codeBlock.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native typed contracts for the exact minimum-offset block-packing path.
  *
  * The four record factories deliberately use different schema identities.
  * A bounded block of samples, a min/max analysis, minimum-relative offsets,
  * and an LSB-first packed payload can have related physical widths without
  * being interchangeable module boundaries.
  */
object ExactBlockBitPackingContracts {
  val sequentialMinMaxIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.statistics.sequential-block-min-max"
  )
  val bitWidthDetectorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.statistics.bit-width-detector"
  )
  val blockOffsetEncoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.block-offset-encoder"
  )
  val serialPackerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.serial-fixed-width-block-packer"
  )
  val serialUnpackerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.serial-fixed-width-block-unpacker"
  )
  val blockOffsetDecoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.block-offset-decoder"
  )

  val exactMinimumOffsetMeaning = "exact-minimum-offset"
  val zeroAnchorAbsoluteErrorIndexMeaning = "zero-anchor-absolute-error-index"
  val roundedStepIndexMeaning = "rounded-step-index"
  val blockDeltaZigZagMeaning = "block-delta-zigzag"
  val blockMinimumBaseMeaning = "block-minimum"
  val zeroAnchorBaseMeaning = "zero-anchor"
  val blockAnchorBaseMeaning = "block-anchor"
  val lsbFirstBitOrder = "lsb-first"

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )

  private def requireInteger(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ScalarFormat.IntegerFormat = {
    require(format != null, "sample format cannot be null")
    require(maxBlockSize >= 1, "maximum block size must be positive")
    format match {
      case integer: ScalarFormat.IntegerFormat => integer
      case _ => throw new IllegalArgumentException(
        s"exact block bit packing requires UInt or SInt, not ${format.canonicalName}"
      )
    }
  }

  private def recordParameter(
      name: String,
      value: String
  ): RecordParameterBinding = RecordParameterBinding(name, value)

  /** Exact samples plus their ordered minimum and maximum. */
  def minMaxBlock(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.NumericBlockRecord = {
    val integer = requireInteger(format, maxBlockSize)
    PayloadType.NumericBlockRecord(
      "modularhwcomp.record.exact-min-max-block",
      integer,
      maxBlockSize
    )
  }

  /** Min/max record extended with exact range and required offset bit width. */
  def analyzedBlock(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.NumericBlockRecord = {
    val integer = requireInteger(format, maxBlockSize)
    PayloadType.NumericBlockRecord(
      "modularhwcomp.record.exact-analyzed-block",
      integer,
      maxBlockSize,
      Vector(recordParameter("code-meaning", exactMinimumOffsetMeaning))
    )
  }

  /** Unsigned fixed-width codes with their source and base semantics. */
  def codeBlock(
      sourceFormat: ScalarFormat,
      codeBits: Int,
      maxBlockSize: Int,
      codeMeaning: String,
      baseMeaning: String
  ): PayloadType.NumericBlockRecord = {
    val integer = requireInteger(sourceFormat, maxBlockSize)
    require(codeBits >= 1, "fixed-width code representation must be positive")
    PayloadType.NumericBlockRecord(
      "modularhwcomp.record.fixed-width-code-block",
      ScalarFormat.UInt(codeBits),
      maxBlockSize,
      Vector(
        recordParameter("base-meaning", baseMeaning),
        recordParameter("code-meaning", codeMeaning),
        recordParameter("source-format", integer.canonicalName)
      )
    )
  }

  /** Samples normalized to exact unsigned offsets from the ordered minimum. */
  def offsetBlock(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.NumericBlockRecord =
    codeBlock(
      format,
      requireInteger(format, maxBlockSize).storageBits,
      maxBlockSize,
      exactMinimumOffsetMeaning,
      blockMinimumBaseMeaning
    )

  /**
    * Serialized unsigned-code payload. `leadingZeroLane` is part of the
    * payload meaning because an omitted, implicit zero lane cannot connect to
    * the ordinary all-lanes packer without an explicit adapter.
    */
  def packedCodeBlock(
      sourceFormat: ScalarFormat,
      codeBits: Int,
      maxBlockSize: Int,
      leadingZeroLane: Boolean,
      codeMeaning: String,
      baseMeaning: String
  ): PayloadType.NumericBlockRecord = {
    val integer = requireInteger(sourceFormat, maxBlockSize)
    require(codeBits >= 1, "fixed-width code representation must be positive")
    PayloadType.NumericBlockRecord(
      "modularhwcomp.record.fixed-width-packed-code-block",
      ScalarFormat.UInt(codeBits),
      maxBlockSize,
      Vector(
        recordParameter("base-meaning", baseMeaning),
        recordParameter("bit-order", lsbFirstBitOrder),
        recordParameter("code-meaning", codeMeaning),
        recordParameter("leading-zero-lane", leadingZeroLane.toString),
        recordParameter("source-format", integer.canonicalName)
      )
    )
  }

  /** Exact serialized minimum-offset payload convenience profile. */
  def packedBlock(
      format: ScalarFormat,
      maxBlockSize: Int,
      leadingZeroLane: Boolean
  ): PayloadType.NumericBlockRecord =
    packedCodeBlock(
      format,
      requireInteger(format, maxBlockSize).storageBits,
      maxBlockSize,
      leadingZeroLane,
      exactMinimumOffsetMeaning,
      blockMinimumBaseMeaning
    )

  private def contractParameters(
      format: ScalarFormat.IntegerFormat,
      maxBlockSize: Int,
      extras: (String, String)*
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      (Seq(
        "format" -> format.canonicalName,
        "max-block-size" -> maxBlockSize.toString
      ) ++ extras): _*
    )

  /** Contract for [[modularhwcomp.statistics.SequentialBlockMinMax]]. */
  def sequentialBlockMinMax(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val integer = requireInteger(format, maxBlockSize)
    ModuleContract(
      identity = sequentialMinMaxIdentity,
      displayName = "Sequential exact block min/max",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          PayloadType.Block(integer, maxBlockSize), blockData,
          "bounded integer samples with canonical frame and block metadata"
        ),
        PortContract(
          "out", PortDirection.Output,
          minMaxBlock(integer, maxBlockSize), blockData,
          "the same samples and metadata with exact signed or unsigned min/max"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = contractParameters(integer, maxBlockSize)
    )
  }

  /** Contract for [[modularhwcomp.statistics.BitWidthDetector]]. */
  def bitWidthDetector(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val integer = requireInteger(format, maxBlockSize)
    ModuleContract(
      identity = bitWidthDetectorIdentity,
      displayName = "Exact block range bit-width detector",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          minMaxBlock(integer, maxBlockSize), blockData,
          "integer samples with an already ordered exact minimum and maximum"
        ),
        PortContract(
          "out", PortDirection.Output,
          analyzedBlock(integer, maxBlockSize), blockData,
          "the unchanged block plus exact range, constant flag, and required width"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = contractParameters(integer, maxBlockSize)
    )
  }

  /** Contract for [[modularhwcomp.coding.BlockOffsetEncoder]]. */
  def blockOffsetEncoder(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val integer = requireInteger(format, maxBlockSize)
    ModuleContract(
      identity = blockOffsetEncoderIdentity,
      displayName = "Exact minimum-offset block encoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          analyzedBlock(integer, maxBlockSize), blockData,
          "exact analyzed block whose ordered minimum becomes the stored base"
        ),
        PortContract(
          "out", PortDirection.Output,
          offsetBlock(integer, maxBlockSize), blockData,
          "exact minimum-relative codes with the original block metadata"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(blockOffsetDecoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = contractParameters(integer, maxBlockSize)
    )
  }

  /** Contract for [[modularhwcomp.coding.SerialFixedWidthBlockPacker]]. */
  def serialFixedWidthBlockPacker(
      format: ScalarFormat,
      maxBlockSize: Int,
      codeMeaning: String = exactMinimumOffsetMeaning,
      baseMeaning: String = blockMinimumBaseMeaning,
      codeBits: Int = -1
  ): ModuleContract = {
    val integer = requireInteger(format, maxBlockSize)
    val resolvedCodeBits = if (codeBits == -1) integer.storageBits else codeBits
    val inputPayload = codeBlock(
      integer, resolvedCodeBits, maxBlockSize, codeMeaning, baseMeaning)
    val outputPayload = packedCodeBlock(
      integer, resolvedCodeBits, maxBlockSize, leadingZeroLane = false,
      codeMeaning, baseMeaning)
    ModuleContract(
      identity = serialPackerIdentity,
      displayName = "Serial fixed-width unsigned-code block packer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, inputPayload, blockData,
          s"unsigned $codeMeaning lanes with $baseMeaning base semantics"
        ),
        PortContract(
          "out", PortDirection.Output, outputPayload, blockData,
          s"the exact LSB-first packed $codeMeaning payload"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(serialUnpackerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = contractParameters(
        integer,
        maxBlockSize,
        "base-meaning" -> baseMeaning,
        "code-bits" -> resolvedCodeBits.toString,
        "code-meaning" -> codeMeaning
      )
    )
  }

  /**
    * Contract for [[modularhwcomp.coding.SerialFixedWidthBlockUnpacker]].
    * Only the ordinary all-lanes form is the reciprocal inverse of the serial
    * packer. The implicit-leading-zero form remains exact but names no inverse.
    */
  def serialFixedWidthBlockUnpacker(
      format: ScalarFormat,
      maxBlockSize: Int,
      leadingZeroLane: Boolean = false,
      codeMeaning: String = exactMinimumOffsetMeaning,
      baseMeaning: String = blockMinimumBaseMeaning,
      codeBits: Int = -1
  ): ModuleContract = {
    val integer = requireInteger(format, maxBlockSize)
    val resolvedCodeBits = if (codeBits == -1) integer.storageBits else codeBits
    val inputPayload = packedCodeBlock(
      integer, resolvedCodeBits, maxBlockSize, leadingZeroLane,
      codeMeaning, baseMeaning)
    val outputPayload = codeBlock(
      integer, resolvedCodeBits, maxBlockSize, codeMeaning, baseMeaning)
    ModuleContract(
      identity = serialUnpackerIdentity,
      displayName = if (leadingZeroLane)
        "Serial fixed-width code unpacker with implicit leading zero"
      else "Serial fixed-width unsigned-code block unpacker",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, inputPayload, blockData,
          if (leadingZeroLane)
            s"LSB-first $codeMeaning payload with an implicit zero lane"
          else s"LSB-first $codeMeaning payload containing every lane"
        ),
        PortContract(
          "out", PortDirection.Output, outputPayload, blockData,
          s"exact reconstructed unsigned $codeMeaning lanes"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = if (leadingZeroLane) None else Some(serialPackerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = contractParameters(
        integer,
        maxBlockSize,
        "base-meaning" -> baseMeaning,
        "code-bits" -> resolvedCodeBits.toString,
        "code-meaning" -> codeMeaning,
        "leading-zero-lane" -> leadingZeroLane.toString
      )
    )
  }

  /** Contract for [[modularhwcomp.coding.BlockOffsetDecoder]]. */
  def blockOffsetDecoder(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val integer = requireInteger(format, maxBlockSize)
    ModuleContract(
      identity = blockOffsetDecoderIdentity,
      displayName = "Exact minimum-offset block decoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          offsetBlock(integer, maxBlockSize), blockData,
          "exact minimum-relative codes and their stored base"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.Block(integer, maxBlockSize), blockData,
          "the original signed or unsigned integer sample bit patterns"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(blockOffsetEncoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = contractParameters(integer, maxBlockSize)
    )
  }
}
