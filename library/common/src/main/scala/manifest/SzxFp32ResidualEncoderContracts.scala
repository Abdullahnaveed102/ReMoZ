/*
 * ReMoZ | manifest | SzxFp32ResidualEncoderContracts
 *
 * Native contract for upstream-aligned SZx binary32 residual symbol creation.
 * - Methods: configPayload, resultPayload, service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for upstream-aligned SZx binary32 residual symbol creation. */
object SzxFp32ResidualEncoderContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.szx.binary32-residual-encoder"
  )

  private def addressBits(maxBlockSize: Int): Int = {
    require(maxBlockSize >= 1 && maxBlockSize <= 4096,
      "SZx binary32 residual capacity must be in [1, 4096]")
    math.max(1,
      Integer.SIZE - Integer.numberOfLeadingZeros(maxBlockSize - 1))
  }

  def configPayload(maxBlockSize: Int): PayloadType.NumericRecord = {
    addressBits(maxBlockSize)
    PayloadType.NumericRecord(
      s"modularhwcomp.record.szx-binary32-residual-config-$maxBlockSize",
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("block_index", ScalarFormat.UInt(32)),
        NumericRecordField("item_count", ScalarFormat.UInt(32)),
        NumericRecordField("last_block", ScalarFormat.UInt(1)),
        NumericRecordField("required_bits", ScalarFormat.UInt(6)),
        NumericRecordField("stored_median_bits", ScalarFormat.binary32)
      )
    )
  }

  def resultPayload(maxBlockSize: Int): PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      s"modularhwcomp.record.szx-binary32-residual-symbol-$maxBlockSize",
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("block_index", ScalarFormat.UInt(32)),
        NumericRecordField("item_count", ScalarFormat.UInt(32)),
        NumericRecordField("last_block", ScalarFormat.UInt(1)),
        NumericRecordField("position", ScalarFormat.UInt(addressBits(maxBlockSize))),
        NumericRecordField("required_bytes", ScalarFormat.UInt(3)),
        NumericRecordField("leading_bytes", ScalarFormat.UInt(2)),
        NumericRecordField("transmitted_bytes", ScalarFormat.UInt(3)),
        NumericRecordField("delta_bits", ScalarFormat.binary32),
        NumericRecordField("truncated_word", ScalarFormat.UInt(32)),
        NumericRecordField("arithmetic_exception_flags", ScalarFormat.UInt(5)),
        NumericRecordField("is_valid", ScalarFormat.UInt(1)),
        NumericRecordField("status", ScalarFormat.UInt(4))
      )
    )

  private val blockConfig = PortSemantics(
    PortRole.Configuration,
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
  private val configError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val blockAbort = PortSemantics(
    PortRole.Sideband,
    TransferProtocol.Combinational,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  def service(maxBlockSize: Int): ModuleContract = {
    addressBits(maxBlockSize)
    val config = configPayload(maxBlockSize)
    val result = resultPayload(maxBlockSize)
    val policy = NumericOperationPolicy(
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
        statusOutput = Some("cfg_error"),
        fallback = Some(RejectFallback(
          "out",
          "modularhwcomp.fallback.canonical-zero-invalid-result"
        ))
      )),
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "delta_bits")
      ),
      inputDomains = Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("cfg", "stored_median_bits"),
          NumericInputDomain.Finite),
        ScopedNumericInputDomain(
          NumericFieldReference("in", "stored_bits"),
          NumericInputDomain.Finite)
      )
    )

    ModuleContract(
      identity = identity,
      displayName = "SZx binary32 residual and leading-byte symbol encoder",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "abort",
          PortDirection.Input,
          PayloadType.Bits(1, BitOrder.LeastSignificantFirst),
          blockAbort,
          "parent-owned cancellation clears retained block state; no partial " +
            "symbol may be reused after assertion; cfg.ready remains low until " +
            "any already-launched iterative arithmetic response is discarded"
        ),
        PortContract(
          "cfg",
          PortDirection.Input,
          config,
          blockConfig,
          "one nonconstant block tag, required_bits in [9,32], and finite " +
            "stored median; configuration is owned until every position emits"
        ),
        PortContract(
          "cfg_error",
          PortDirection.Output,
          PayloadType.Bits(4, BitOrder.LeastSignificantFirst),
          configError,
          "one UnsupportedConfig pulse for each rejected block configuration"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          RawBlockBinary32NumericViewContracts.numericResponse(maxBlockSize),
          addressedData,
          "one finite source sample for every position in strict increasing " +
            "order, with an exact tag match to the retained configuration"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          result,
          addressedData,
          "delta_bits is RNE(sample-storedMedian); truncated_word removes the " +
            "configured low padding bits; leading_bytes is the exact two-bit " +
            "upstream reuse count against the preceding truncated word, and " +
            "transmitted_bytes is required_bytes-min(leading,required); the " +
            "atomic symbol is retained under backpressure"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(SzxFp32ResidualDecoderContracts.identity),
      reuseScope = ReuseScope.FamilyCore("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "source-format" -> ScalarFormat.binary32.canonicalName
      ),
      numericOperationPolicy = Some(policy)
    )
  }
}
