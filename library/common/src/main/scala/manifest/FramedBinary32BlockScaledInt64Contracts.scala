/*
 * ReMoZ | manifest | FramedBinary32BlockScaledInt64Contracts
 *
 * Native schema-1.6 contracts for checked exact binary32 dyadic block scaling.
 * - Methods: dyadicRecord, blockTag, scaledRecord.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.6 contracts for checked exact binary32 dyadic block scaling.
  *
  * The forward module creates an exact signed-64 candidate only when every
  * finite-normal dyadic fits at the minimum exponent shared by the block.  Its
  * backpressured decision is the sole reject indication.  The parent owns the
  * original raw block and chooses fallback; neither module emits raw data.
  */
object FramedBinary32BlockScaledInt64Contracts {
  val scalerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-binary32-dyadic-to-scaled-int64"
  )
  val unscalerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-scaled-int64-to-binary32-dyadic"
  )

  val scaledRecordSchema: String =
    "modularhwcomp.record.framed-binary32-scaled-int64-domain"
  val decisionRecordSchema: String =
    "modularhwcomp.record.binary32-block-scale-decision"
  val blockTagRecordSchema: String =
    "modularhwcomp.record.block-tag"

  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val blockDecision = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 4096,
      "binary32 signed-64 contract block capacity must be in [1, 4096]"
    )
    maxBlockSize
  }

  private def parameters(
      maxBlockSize: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> ScalarFormat.binary32.canonicalName,
      "max-block-size" -> checkedCapacity(maxBlockSize).toString,
      "scaled-format" -> ScalarFormat.SInt(64).canonicalName
    )

  def dyadicRecord: PayloadType.FramedNumericRecord =
    FramedBinary32DyadicContracts.dyadicRecord(lanes = 1)

  /** Canonical frame/block identity and authoritative bounded item count. */
  def blockTag(maxBlockSize: Int): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    PayloadType.Record(
      blockTagRecordSchema,
      Vector(
        RecordParameterBinding("block-capacity", maxBlockSize.toString),
        RecordParameterBinding("block-index-bits", "32"),
        RecordParameterBinding("frame-id-bits", "16"),
        RecordParameterBinding("item-count-bits", "32"),
        RecordParameterBinding("last-block-bits", "1")
      )
    )
  }

  /** One scalar beat; scale is carried once by the preceding decision. */
  def scaledRecord(
      maxBlockSize: Int
  ): PayloadType.FramedNumericRecord = {
    checkedCapacity(maxBlockSize)
    PayloadType.FramedNumericRecord(
      scaledRecordSchema,
      Vector(
        NumericRecordField("scaled_value", ScalarFormat.SInt(64)),
        NumericRecordField("bypass_bits", ScalarFormat.binary32),
        NumericRecordField("bypass", ScalarFormat.UInt(1))
      ),
      lanes = 1,
      parameters = Vector(
        RecordParameterBinding("block-capacity", maxBlockSize.toString),
        RecordParameterBinding("block-scale-carrier", "preceding-success-decision"),
        RecordParameterBinding("numeric-meaning", "signed-integer-times-power-of-two"),
        RecordParameterBinding("scalar-stream", "one-active-sample-per-beat")
      )
    )
  }

  /** Tagged available/status/scale metadata; only candidate scale zeros on reject. */
  def decision(
      maxBlockSize: Int
  ): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    PayloadType.Record(
      decisionRecordSchema,
      Vector(
        RecordParameterBinding("block-capacity", maxBlockSize.toString),
        RecordParameterBinding("candidate-scale-on-reject", "canonical-zero"),
        RecordParameterBinding("full-block-tag-on-every-outcome", "required"),
        RecordParameterBinding("item-count-bits", "32"),
        RecordParameterBinding("raw-owner", "parent-pipeline"),
        RecordParameterBinding("scale-bits", "9"),
        RecordParameterBinding(
          "status-domain",
          "success-unsupportedconfig-protocolviolation-malformedstream-arithmeticoverflow"
        )
      )
    )
  }

  /** Exact values, exact bypass bits, and explicit reject rather than wrap. */
  val exactCheckedPolicy: NumericOperationPolicy = NumericOperationPolicy(
    rounding = RoundingMode.Exact,
    nan = NaNPolicy.PreservePayload,
    infinity = InfinityPolicy.Preserve,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.Reject,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.SInt(64),
    errorGuarantee = ErrorGuarantee.ExactValue,
    rejectEnforcement = Some(RejectEnforcement(
      statusOutput = Some("decision")
    ))
  )

  def scaler(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = scalerIdentity,
      displayName = "Checked framed binary32 dyadic to signed-64 block scaler",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          blockTag(maxBlockSize),
          blockConfiguration,
          "one authoritative BlockTag per transaction; itemCount in " +
            "[1,maxBlockSize] selects exactly how many scalar input beats are " +
            "captured, while frameId, blockIndex, and lastBlock are retained " +
            "unchanged on every decision"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          dyadicRecord,
          blockData,
          "exactly cfg.itemCount scalar dyadic beats; nSamples must equal one, " +
            "frameStart is set only on position zero when blockIndex is zero, " +
            "frameEnd is set only on the final position when lastBlock is set, " +
            "and interior block positions carry neither marker"
        ),
        PortContract(
          "decision",
          PortDirection.Output,
          decision(maxBlockSize),
          blockDecision,
          "exactly one stable backpressured decision per cfg; the complete cfg " +
            "tag is retained on Success, UnsupportedConfig, ProtocolViolation, " +
            "MalformedStream, or ArithmeticOverflow; only Success publishes " +
            "candidateAvailable and the exact minimum numeric exponent; any " +
            "failure zeros scale and causes no out transfer, with protocol " +
            "failure taking precedence over malformed fields and arithmetic " +
            "overflow; the parent retains and selects matching raw data"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          scaledRecord(maxBlockSize),
          blockData,
          "exists only after an accepted successful decision and then emits " +
            "exactly tag.itemCount scalar beats; numeric values equal coefficient " +
            "shifted by exponent-minus-scale with checked signed-64 fit, while " +
            "bypass positions retain the identical non-finite-normal stored " +
            "bits and use canonical-zero scaled values"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(unscalerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(maxBlockSize),
      numericOperationPolicy = Some(exactCheckedPolicy)
    )
  }

  def unscaler(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = unscalerIdentity,
      displayName = "Checked framed signed-64 block to binary32 dyadic unscaler",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "descriptor",
          PortDirection.Input,
          decision(maxBlockSize),
          blockDecision,
          "one tagged successful available scaler decision with tag.itemCount " +
            "in [1,maxBlockSize] and a canonical binary32 dyadic scale; invalid " +
            "descriptor configuration produces a tagged UnsupportedConfig " +
            "decision before any data acceptance"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          scaledRecord(maxBlockSize),
          blockData,
          "exactly descriptor.tag.itemCount scalar beats with BlockTag-derived " +
            "outer-frame markers, " +
            "zero placeholders, and either one nonzero signed-64 numeric value " +
            "or one exact non-finite-normal bypass pattern at each position"
        ),
        PortContract(
          "decision",
          PortDirection.Output,
          decision(maxBlockSize),
          blockDecision,
          "one stable backpressured tagged Success decision after complete " +
            "reciprocal validation, or UnsupportedConfig, ProtocolViolation, " +
            "or MalformedStream with scale zero and no out transfer; the full " +
            "input tag is retained on failure and validation is block atomic"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          dyadicRecord,
          blockData,
          "after an accepted Success decision, the exact original canonical " +
            "dyadic scalar stream: numeric integers are stripped to their " +
            "unique odd coefficient with the removed power added to scale, " +
            "and bypass positions, stored bits, and frame markers are unchanged"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(scalerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(maxBlockSize),
      numericOperationPolicy = Some(exactCheckedPolicy)
    )
  }
}
