/*
 * ReMoZ | manifest | SzxFp32PrecisionSelectorContracts
 *
 * Native contract for the upstream-aligned SZx FP32 precision selector.
 * - Methods: resultPayload, service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for the upstream-aligned SZx FP32 precision selector. */
object SzxFp32PrecisionSelectorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.szx.binary32-precision-selector"
  )
  val configSchema =
    "modularhwcomp.record.szx-binary32-absolute-error-config"

  val configPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    configSchema,
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("error_bound_bits", ScalarFormat.binary32)
    )
  )

  def resultPayload(maxBlockSize: Int): PayloadType.NumericRecord = {
    require(maxBlockSize >= 1,
      "SZx binary32 precision-selector capacity must be positive")
    PayloadType.NumericRecord(
      s"modularhwcomp.record.szx-binary32-precision-summary-$maxBlockSize",
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("block_index", ScalarFormat.UInt(32)),
        NumericRecordField("item_count", ScalarFormat.UInt(32)),
        NumericRecordField("last_block", ScalarFormat.UInt(1)),
        NumericRecordField("constant_block", ScalarFormat.UInt(1)),
        NumericRecordField("required_bits", ScalarFormat.UInt(6)),
        NumericRecordField("stored_median_bits", ScalarFormat.binary32),
        NumericRecordField("arithmetic_exception_flags", ScalarFormat.UInt(5)),
        NumericRecordField("is_valid", ScalarFormat.UInt(1)),
        NumericRecordField("status", ScalarFormat.UInt(4))
      )
    )
  }

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )
  private val configuration = PortSemantics(
    role = PortRole.Configuration,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Configuration,
    ordering = OrderingSemantics.InOrder
  )
  private val statusPulse = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ValidPulse,
    boundary = BoundarySemantics.Configuration,
    ordering = OrderingSemantics.InOrder
  )

  val numericPolicy: NumericOperationPolicy = NumericOperationPolicy(
    rounding = RoundingMode.Exact,
    nan = NaNPolicy.Reject,
    infinity = InfinityPolicy.Reject,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.NotApplicable,
    comparison = ComparisonPolicy.StoredBitOrder,
    intermediateFormat = ScalarFormat.binary32,
    errorGuarantee = ErrorGuarantee.ExactValue,
    rejectEnforcement = Some(RejectEnforcement(
      statusOutput = Some("cfg_error"),
      fallback = Some(RejectFallback(
        "out",
        "modularhwcomp.fallback.canonical-zero-invalid-result"
      ))
    )),
    inputDomains = Vector(
      ScopedNumericInputDomain(
        NumericFieldReference("cfg", "error_bound_bits"),
        NumericInputDomain.PositiveFiniteNonzero),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "min_bits"),
        NumericInputDomain.Finite),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "max_bits"),
        NumericInputDomain.Finite),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "radius_bits"),
        NumericInputDomain.NonnegativeFinite),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "median_bits"),
        NumericInputDomain.Finite)
    )
  )

  def service(maxBlockSize: Int): ModuleContract = {
    require(maxBlockSize >= 1,
      "SZx binary32 precision-selector capacity must be positive")
    ModuleContract(
      identity = identity,
      displayName = "SZx binary32 constant and retained-precision selector",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          configPayload,
          configuration,
          "one positive finite binary32 absolute-error bound per frame"
        ),
        PortContract(
          "cfg_error",
          PortDirection.Output,
          PayloadType.Bits(4, BitOrder.LeastSignificantFirst),
          statusPulse,
          "one UnsupportedConfig pulse for every rejected bound"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          SzxFp32StatisticsContracts.medianPayload(maxBlockSize),
          blockData,
          "one successful compact SZx median summary with matching frame ID"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          resultPayload(maxBlockSize),
          blockData,
          "a radius<=bound constant candidate is emitted only after exact " +
            "stored-word proofs for both extrema against the final median; " +
            "otherwise required_bits is exactly " +
            "max(9,10+exp32(radius)-exp64(bound)) capped at 32; unsigned stored-" +
            "bit comparison equals numeric order for the positive operands; an uncapped " +
            "value above 32 forces stored_median_bits to +0; the complete " +
            "record is retained under backpressure; a failed exact proof emits " +
            "one zero-payload ErrorBoundViolation record that preserves the " +
            "accepted block tag for parent-owned artifact release"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FamilyCore("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "source-format" -> ScalarFormat.binary32.canonicalName
      ),
      numericOperationPolicy = Some(numericPolicy)
    )
  }
}
