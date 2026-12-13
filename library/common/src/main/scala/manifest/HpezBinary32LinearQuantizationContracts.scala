/*
 * ReMoZ | manifest | HpezBinary32LinearQuantizationContracts
 *
 * Strict native contracts for the reference-aligned HPEZ quantizer pair.
 * - Definitions: HpezBinary32LinearQuantizerContracts,
 *   HpezBinary32LinearReconstructorContracts.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contracts for the reference-aligned HPEZ quantizer pair. */
object HpezBinary32LinearQuantizerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.hpez.binary32-linear-quantizer")
  val configSchema = "modularhwcomp.record.hpez-binary32-quantizer-config"
  val resultSchema = "modularhwcomp.record.hpez-binary32-quantized-sample"

  val configPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    configSchema,
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("level", ScalarFormat.UInt(3)),
      NumericRecordField("error_bound_bits", ScalarFormat.binary64)))
  val predictionPayload: PayloadType.NumericRecord =
    HpezBinary32InterpolationPredictorContracts.resultPayload
  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("quant_index", ScalarFormat.UInt(16)),
      NumericRecordField("reconstructed_bits", ScalarFormat.binary32),
      NumericRecordField("unpredictable", ScalarFormat.UInt(1)),
      NumericRecordField("unpredictable_bits", ScalarFormat.binary32),
      NumericRecordField("arithmetic_exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("status", ScalarFormat.UInt(4)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))))

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Reference HPEZ mixed-precision binary32 quantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "cfg", PortDirection.Input, configPayload, configuration,
        "one QoZ level and positive finite nonzero binary64 absolute-error " +
          "bound; configurations may change only between ordered samples"),
      PortContract(
        "cfg_error", PortDirection.Output,
        PayloadType.Bits(4, BitOrder.LeastSignificantFirst), status,
        "UnsupportedConfig pulse for a rejected bound or level outside 1..4"),
      PortContract(
        "in", PortDirection.Input, predictionPayload, beat,
        "one ordered HPEZ finite binary32 prediction result"),
      PortContract(
        "out", PortDirection.Output, resultPayload, beat,
        "one retained QoZ-compatible radius-32768 index and reconstructed " +
          "dependency; index zero stores the exact original FP32 word in the " +
          "unpredictable side field, while a nonzero index is proof-gated by " +
          "abs(binary32(reconstructed-original)) <= binary64(error bound)")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.AbsoluteErrorBound(
      "abs(binary32(reconstructed-original)) <= binary64(error_bound_bits)"),
    maxOutputPerInput = Some(1),
    inverse = Some(ModuleIdentity.requireValid(
      "modularhwcomp.family.hpez.binary32-linear-reconstructor")),
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-linear-quantizer",
      "index-radius" -> "32768",
      "operation-order" -> (
        "binary32-difference-binary64-scale-int32-truncate-" +
          "binary64-reconstruct-binary32-narrow-binary32-error-proof"),
      "reconstruction-service" ->
        Binary32SignedCoefficientScaleAddContracts.identity.value,
      "proof-service" ->
        Binary32Binary64AbsoluteErrorCheckerContracts.identity.value),
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.PreservePayload,
      infinity = InfinityPolicy.Preserve,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.PreserveDistinct,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary64,
      errorGuarantee = ErrorGuarantee.Absolute,
      errorBoundSource = Some(ErrorBoundSource.ConfigurationField(
        configSchema, "error_bound_bits")),
      rejectEnforcement = Some(RejectEnforcement(
        statusOutput = Some("cfg_error"),
        fallback = Some(RejectFallback(
          "out", "modularhwcomp.fallback.exact-raw-sample")))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("cfg", "error_bound_bits"),
        NumericInputDomain.PositiveFiniteNonzero)))))
}

object HpezBinary32LinearReconstructorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.hpez.binary32-linear-reconstructor")
  val recoverySchema = "modularhwcomp.record.hpez-binary32-recovery-sample"
  val resultSchema = "modularhwcomp.record.hpez-binary32-reconstructed-sample"

  val configPayload: PayloadType.NumericRecord =
    HpezBinary32LinearQuantizerContracts.configPayload
  val recoveryPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    recoverySchema,
    Vector(
      NumericRecordField("quant_index", ScalarFormat.UInt(16)),
      NumericRecordField("predicted_bits", ScalarFormat.binary32),
      NumericRecordField("unpredictable_bits", ScalarFormat.binary32),
      NumericRecordField("arithmetic_exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("status", ScalarFormat.UInt(4)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))))
  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("reconstructed_bits", ScalarFormat.binary32),
      NumericRecordField("arithmetic_exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("status", ScalarFormat.UInt(4)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))))

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Reference HPEZ mixed-precision binary32 reconstructor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "cfg", PortDirection.Input, configPayload, configuration,
        "the same ordered HPEZ level and binary64 error bound used by the " +
          "matched forward quantizer"),
      PortContract(
        "cfg_error", PortDirection.Output,
        PayloadType.Bits(4, BitOrder.LeastSignificantFirst), status,
        "UnsupportedConfig pulse for a rejected bound or level outside 1..4"),
      PortContract(
        "in", PortDirection.Input, recoveryPayload, beat,
        "one ordered index joined with its regenerated prediction; index zero " +
          "selects any exact FP32 unpredictable word, while nonzero indices " +
          "require canonical-zero unpredictable_bits and a finite prediction"),
      PortContract(
        "out", PortDirection.Output, resultPayload, beat,
        "one retained exact result of the QoZ expression float(double(pred) + " +
          "double(2*(index-32768))*error_bound), or the exact raw side word " +
          "when index is zero")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(HpezBinary32LinearQuantizerContracts.identity),
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-linear-recover",
      "index-radius" -> "32768",
      "reconstruction-service" ->
        Binary32SignedCoefficientScaleAddContracts.identity.value),
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.PreservePayload,
      infinity = InfinityPolicy.Preserve,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.PreserveDistinct,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary64,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "reconstructed_bits")),
      rejectEnforcement = Some(RejectEnforcement(
        statusOutput = Some("cfg_error"))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("cfg", "error_bound_bits"),
        NumericInputDomain.PositiveFiniteNonzero)))))
}
