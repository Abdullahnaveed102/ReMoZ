/*
 * ReMoZ | manifest | SzxFp32ResidualDecoderContracts
 *
 * Native contract for reciprocal upstream-SZx binary32 residual reconstruction.
 * - Methods: fragmentPayload, resultPayload, service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for reciprocal upstream-SZx binary32 residual reconstruction. */
object SzxFp32ResidualDecoderContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.szx.binary32-residual-decoder"
  )

  private def addressBits(maxBlockSize: Int): Int = {
    require(maxBlockSize >= 1 && maxBlockSize <= 4096,
      "SZx binary32 residual capacity must be in [1, 4096]")
    math.max(1,
      Integer.SIZE - Integer.numberOfLeadingZeros(maxBlockSize - 1))
  }

  def fragmentPayload(maxBlockSize: Int): PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      s"modularhwcomp.record.szx-binary32-residual-fragment-$maxBlockSize",
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("block_index", ScalarFormat.UInt(32)),
        NumericRecordField("item_count", ScalarFormat.UInt(32)),
        NumericRecordField("last_block", ScalarFormat.UInt(1)),
        NumericRecordField("position", ScalarFormat.UInt(addressBits(maxBlockSize))),
        NumericRecordField("required_bytes", ScalarFormat.UInt(3)),
        NumericRecordField("leading_bytes", ScalarFormat.UInt(2)),
        NumericRecordField("transmitted_bytes", ScalarFormat.UInt(3)),
        NumericRecordField("residual_bytes", ScalarFormat.UInt(32))
      )
    )

  def resultPayload(maxBlockSize: Int): PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      s"modularhwcomp.record.szx-binary32-reconstructed-sample-$maxBlockSize",
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("block_index", ScalarFormat.UInt(32)),
        NumericRecordField("item_count", ScalarFormat.UInt(32)),
        NumericRecordField("last_block", ScalarFormat.UInt(1)),
        NumericRecordField("position", ScalarFormat.UInt(addressBits(maxBlockSize))),
        NumericRecordField("stored_bits", ScalarFormat.binary32),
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

  def service(maxBlockSize: Int): ModuleContract = {
    addressBits(maxBlockSize)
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
        NumericFieldReference("out", "stored_bits")
      ),
      inputDomains = Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("cfg", "stored_median_bits"),
          NumericInputDomain.Finite)
      )
    )

    ModuleContract(
      identity = identity,
      displayName = "SZx binary32 residual and leading-byte decoder",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          SzxFp32ResidualEncoderContracts.configPayload(maxBlockSize),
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
          fragmentPayload(maxBlockSize),
          addressedData,
          "one parsed upstream SZx residual fragment per position in strict " +
            "order; bytes at or above transmitted_bytes are canonical zero"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          resultPayload(maxBlockSize),
          addressedData,
          "omitted leading bytes are restored from the preceding decoded " +
            "truncated word, discarded low bytes are restored as zero, and " +
            "stored_bits is RNE(restored_delta+stored_median); malformed " +
            "records produce one retained canonical invalid result"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(SzxFp32ResidualEncoderContracts.identity),
      reuseScope = ReuseScope.FamilyCore("szx"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "source-format" -> ScalarFormat.binary32.canonicalName
      ),
      numericOperationPolicy = Some(policy)
    )
  }
}
