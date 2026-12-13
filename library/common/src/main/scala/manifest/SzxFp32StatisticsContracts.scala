/*
 * ReMoZ | manifest | SzxFp32StatisticsContracts
 *
 * Native contracts for the compact statistics spine of the upstream-aligned SZx binary32
 * block profile.
 * - Methods: radiusPayload, medianPayload, radius.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the compact statistics spine of the upstream-aligned
  * SZx binary32 block profile.
  *
  * Samples remain in the parent artifact store. These records carry only a
  * BlockTag and the exact statistics required by the following SZx stage.
  */
object SzxFp32StatisticsContracts {
  val radiusIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.szx.binary32-radius-deriver"
  )
  val medianIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.szx.binary32-median-deriver"
  )

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )

  private def requireCapacity(maxBlockSize: Int): Unit =
    require(maxBlockSize >= 1, "SZx binary32 block capacity must be positive")

  private def tagFields: Vector[NumericRecordField] = Vector(
    NumericRecordField("frame_id", ScalarFormat.UInt(16)),
    NumericRecordField("block_index", ScalarFormat.UInt(32)),
    NumericRecordField("item_count", ScalarFormat.UInt(32)),
    NumericRecordField("last_block", ScalarFormat.UInt(1))
  )

  def radiusPayload(maxBlockSize: Int): PayloadType.NumericRecord = {
    requireCapacity(maxBlockSize)
    PayloadType.NumericRecord(
      s"modularhwcomp.record.szx-binary32-radius-summary-$maxBlockSize",
      tagFields ++ Vector(
        NumericRecordField("min_bits", ScalarFormat.binary32),
        NumericRecordField("max_bits", ScalarFormat.binary32),
        NumericRecordField("radius_bits", ScalarFormat.binary32),
        NumericRecordField("arithmetic_exception_flags", ScalarFormat.UInt(5)),
        NumericRecordField("is_valid", ScalarFormat.UInt(1)),
        NumericRecordField("status", ScalarFormat.UInt(4))
      )
    )
  }

  def medianPayload(maxBlockSize: Int): PayloadType.NumericRecord = {
    requireCapacity(maxBlockSize)
    PayloadType.NumericRecord(
      s"modularhwcomp.record.szx-binary32-median-summary-$maxBlockSize",
      tagFields ++ Vector(
        NumericRecordField("min_bits", ScalarFormat.binary32),
        NumericRecordField("max_bits", ScalarFormat.binary32),
        NumericRecordField("radius_bits", ScalarFormat.binary32),
        NumericRecordField("median_bits", ScalarFormat.binary32),
        NumericRecordField("arithmetic_exception_flags", ScalarFormat.UInt(5)),
        NumericRecordField("is_valid", ScalarFormat.UInt(1)),
        NumericRecordField("status", ScalarFormat.UInt(4))
      )
    )
  }

  private def stagedRnePolicy(
      destination: String
  ): NumericOperationPolicy = NumericOperationPolicy(
    rounding = RoundingMode.NearestTiesEven,
    nan = NaNPolicy.Reject,
    infinity = InfinityPolicy.Reject,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.Reject,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.binary32,
    errorGuarantee = ErrorGuarantee.CorrectlyRounded,
    rejectEnforcement = Some(RejectEnforcement(
      fallback = Some(RejectFallback(
        "out",
        "modularhwcomp.fallback.canonical-zero-invalid-result"
      ))
    )),
    correctlyRoundedDestination = Some(
      NumericFieldReference("out", destination)
    )
  )

  def radius(maxBlockSize: Int): ModuleContract = {
    requireCapacity(maxBlockSize)
    ModuleContract(
      identity = radiusIdentity,
      displayName = "SZx binary32 block radius deriver",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          FloatingBlockStatisticsContracts.minMaxSummary(
            ScalarFormat.binary32, maxBlockSize),
          blockData,
          "one compact finite min/max summary with a nonempty bounded BlockTag"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          radiusPayload(maxBlockSize),
          blockData,
          "the unchanged tag and bounds plus radius=RNE(RNE(max-min)*0.5); " +
            "the two operations are separately rounded and never contracted; " +
            "malformed or non-finite results produce a canonical invalid record"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FamilyCore("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "source-format" -> ScalarFormat.binary32.canonicalName
      ),
      numericOperationPolicy = Some(stagedRnePolicy("radius_bits"))
    )
  }

  def median(maxBlockSize: Int): ModuleContract = {
    requireCapacity(maxBlockSize)
    ModuleContract(
      identity = medianIdentity,
      displayName = "SZx binary32 block median deriver",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          radiusPayload(maxBlockSize),
          blockData,
          "one valid compact radius summary from the same-capacity SZx profile"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          medianPayload(maxBlockSize),
          blockData,
          "the unchanged compact predecessor plus median=RNE(min+radius); " +
            "a malformed predecessor or non-finite result produces a canonical " +
            "invalid record retained under backpressure"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FamilyCore("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "source-format" -> ScalarFormat.binary32.canonicalName
      ),
      numericOperationPolicy = Some(stagedRnePolicy("median_bits"))
    )
  }
}
