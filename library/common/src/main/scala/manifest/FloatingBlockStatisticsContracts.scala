/*
 * ReMoZ | manifest | FloatingBlockStatisticsContracts
 *
 * Native contract for floating block statistics with explicit IEEE behavior.
 * - Methods: minMaxSummary, sequentialMinMax.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.FloatingStoredPatternClassifier
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contract for floating block statistics with explicit IEEE behavior.
  *
  * The physical boundary is SampleBlock -> compact tagged min/max summary
  * plus a status pulse. Representation, numeric order, exceptional
  * values, padding, tag preservation, and backpressure are all part of the
  * public contract rather than codec-local assumptions.
  */
object FloatingBlockStatisticsContracts {
  val minMaxIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.statistics.floating-sequential-block-min-max"
  )
  val minMaxSummarySchema: String =
    "modularhwcomp.record.floating-exact-min-max-summary"

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )
  private val errorStatus = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ValidPulse,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )

  private def requireProfile(
      format: ScalarFormat,
      maxBlockSize: Int
  ): FloatingStoredPatternClassifier.Parameters = {
    require(maxBlockSize >= 1,
      "floating block min/max capacity must be positive")
    FloatingStoredPatternClassifier.requireParameters(format)
  }

  def minMaxSummary(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PayloadType.NumericBlockRecord = {
    requireProfile(format, maxBlockSize)
    PayloadType.NumericBlockRecord(
      minMaxSummarySchema,
      format,
      maxBlockSize,
      Vector(
        RecordParameterBinding("accepted-domain", "finite-including-subnormal-and-signed-zero"),
        RecordParameterBinding("inactive-sample-lanes", "canonical-zero"),
        RecordParameterBinding("zero-tie-rule", "retain-first-encountered-stored-pattern")
      )
    )
  }

  private def numericPolicy(format: ScalarFormat): NumericOperationPolicy =
    NumericOperationPolicy(
      rounding = RoundingMode.Exact,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.PreserveDistinct,
      overflow = OverflowPolicy.NotApplicable,
      comparison = ComparisonPolicy.IeeePartialOrder,
      intermediateFormat = format,
      errorGuarantee = ErrorGuarantee.ExactValue,
      rejectEnforcement = Some(RejectEnforcement(
        statusOutput = Some("error")))
    )

  /** Finite numeric minimum/maximum with exact source block preservation. */
  def sequentialMinMax(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    val selected = requireProfile(format, maxBlockSize)
    ModuleContract(
      identity = minMaxIdentity,
      displayName = "Sequential floating block min/max",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = PayloadType.Block(format, maxBlockSize),
          semantics = blockData,
          description =
            "one nonempty bounded block of finite source-format stored values; " +
              "active samples include normals, subnormals, and either signed " +
              "zero; every lane at or above itemCount must be canonical zero"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = minMaxSummary(format, maxBlockSize),
          semantics = blockData,
          description =
            "the unchanged BlockTag plus exact minimum and maximum selected " +
              "by IEEE partial-order comparisons; equal signed " +
              "zeros retain the first encountered stored pattern; the record is " +
              "held stable under backpressure"
        ),
        PortContract(
          name = "error",
          direction = PortDirection.Output,
          payload = PayloadType.Record("modularhwcomp.record.stream-status"),
          semantics = errorStatus,
          description =
            "one ProtocolViolation pulse, with no data record, when any active " +
              "sample is NaN or infinity; invalid itemCount and nonzero inactive " +
              "lanes are assertion-level contract violations"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> selected.sourceFormat.canonicalName,
        "max-block-size" -> maxBlockSize.toString
      ),
      numericOperationPolicy = Some(numericPolicy(selected.sourceFormat))
    )
  }
}
