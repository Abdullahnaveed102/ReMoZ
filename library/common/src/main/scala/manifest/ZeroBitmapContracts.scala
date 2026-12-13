/*
 * ReMoZ | manifest | ZeroBitmapContracts
 *
 * Native contracts for stable zero-pattern compaction and exact reconstruction.
 * - Methods: zeroCompactedBlock, sparseMapBlock, compactor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for stable zero-pattern compaction and exact reconstruction.
  *
  * These primitives inspect stored bits, not numeric values. The distinguished
  * zero is the all-zero stored pattern. For IEEE formats this means positive
  * zero may be compacted while negative zero, NaNs, infinities, and every other
  * nonzero bit pattern are retained exactly.
  */
object ZeroBitmapContracts {
  val compactorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.zero-bitmap-compactor"
  )
  val splitterIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.zero-bitmap-splitter"
  )
  val joinerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.zero-bitmap-joiner"
  )

  val zeroCompactedBlockSchema =
    "modularhwcomp.record.zero-compacted-block"
  val sparseMapBlockSchema =
    "modularhwcomp.record.raw-or-zero-bitmap-block"

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )

  private val commonBitmapParameters = Vector(
    RecordParameterBinding("bitmap-indexing", "bit-i-matches-position-i"),
    RecordParameterBinding("bitmap-padding", "zero-above-item-count"),
    RecordParameterBinding("compacted-value-order", "source-order"),
    RecordParameterBinding("distinguished-zero", "all-zero-stored-pattern")
  )
  private val compactedParameters = commonBitmapParameters ++ Vector(
    RecordParameterBinding("inactive-value-lanes", "canonical-zero"),
    RecordParameterBinding("value-count", "bitmap-popcount")
  )
  private val sparseParameters = commonBitmapParameters ++ Vector(
    RecordParameterBinding("inactive-value-lanes", "unspecified"),
    RecordParameterBinding(
      "raw-mode",
      "zero-bitmap-and-item-count-values"
    ),
    RecordParameterBinding(
      "sparse-mode",
      "value-count-equals-bitmap-popcount"
    )
  )

  private def requireFormat(
      format: ScalarFormat,
      maxBlockSize: Int,
      byteAligned: Boolean
  ): ScalarFormat = {
    require(format != null, "zero-bitmap scalar format cannot be null")
    require(
      maxBlockSize >= 1 && maxBlockSize <= 255,
      "zero-bitmap block capacity must be between 1 and 255"
    )
    if (byteAligned)
      require(
        format.storageBits >= 8 && format.storageBits % 8 == 0,
        "raw/sparse zero-bitmap selection requires a byte-aligned scalar format"
      )
    format
  }

  /** Exact stable-compaction record without a raw-versus-sparse decision. */
  def zeroCompactedBlock(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.ScalarBlockRecord = {
    val checked = requireFormat(format, maxBlockSize, byteAligned = false)
    PayloadType.ScalarBlockRecord(
      zeroCompactedBlockSchema,
      checked,
      maxBlockSize,
      compactedParameters
    )
  }

  /**
    * Raw-or-presence-bitmap record. Canonical cost-based mode selection is a
    * Splitter policy; the Joiner also accepts independently produced valid records.
    */
  def sparseMapBlock(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.ScalarBlockRecord = {
    val checked = requireFormat(format, maxBlockSize, byteAligned = true)
    PayloadType.ScalarBlockRecord(
      sparseMapBlockSchema,
      checked,
      maxBlockSize,
      sparseParameters
    )
  }

  private def parameters(
      format: ScalarFormat,
      maxBlockSize: Int,
      extras: (String, String)*
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      (Vector(
        "format" -> format.canonicalName,
        "max-block-size" -> maxBlockSize.toString
      ) ++ extras): _*
    )

  /**
    * Contract for ZeroBitmapCompactor.
    *
    * The active value prefix contains exactly the nonzero stored patterns in
    * source order. It exposes no encoding-mode or byte-cost decision.
    */
  def compactor(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val checked = requireFormat(format, maxBlockSize, byteAligned = false)
    ModuleContract(
      identity = compactorIdentity,
      displayName = "Stable stored-zero bitmap compactor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          PayloadType.Block(checked, maxBlockSize),
          blockData,
          "bounded scalar patterns; only the all-zero stored pattern is distinguished"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          zeroCompactedBlock(checked, maxBlockSize),
          blockData,
          "position bitmap and stable prefix of every nonzero stored pattern"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        checked,
        maxBlockSize,
        "zero-predicate" -> "all-zero-stored-pattern"
      )
    )
  }

  /**
    * Contract for ZeroBitmapSplitter.
    *
    * Sparse mode is selected only when ceil(itemCount/8) bitmap bytes plus the
    * exact nonzero values are strictly smaller than raw values. Raw wins ties.
    */
  def splitter(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val checked = requireFormat(format, maxBlockSize, byteAligned = true)
    ModuleContract(
      identity = splitterIdentity,
      displayName = "Exact raw-or-zero-bitmap splitter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          PayloadType.Block(checked, maxBlockSize),
          blockData,
          "bounded byte-aligned scalar patterns with canonical block metadata"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          sparseMapBlock(checked, maxBlockSize),
          blockData,
          "canonical raw or strictly smaller zero-bitmap representation"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        checked,
        maxBlockSize,
        "selection-policy" -> "strict-smaller-sparse-raw-wins-ties"
      )
    )
  }

  /**
    * Contract for ZeroBitmapJoiner.
    *
    * The input is already validated: raw records carry a zero bitmap and every
    * active sample, while sparse records have no set bits above itemCount and
    * valueCount equals the bitmap population.
    */
  def joiner(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val checked = requireFormat(format, maxBlockSize, byteAligned = true)
    ModuleContract(
      identity = joinerIdentity,
      displayName = "Exact raw-or-zero-bitmap joiner",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          sparseMapBlock(checked, maxBlockSize),
          blockData,
          "validated raw or presence-bitmap record with source-ordered active values"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          PayloadType.Block(checked, maxBlockSize),
          blockData,
          "the exact original active scalar patterns and block metadata"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        checked,
        maxBlockSize,
        "validation-policy" -> "metadata-and-bitmap-shape"
      )
    )
  }
}
