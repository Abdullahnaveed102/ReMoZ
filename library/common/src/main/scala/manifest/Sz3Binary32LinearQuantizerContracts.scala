/*
 * ReMoZ | manifest | Sz3Binary32LinearQuantizerContracts
 * Native schema-1.7 contract for the proof-gated SZ3 binary32 quantizer.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for the proof-gated SZ3 binary32 quantizer. */
object Sz3Binary32LinearQuantizerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sz3.binary32-linear-quantizer"
  )
  val configSchema = "modularhwcomp.record.sz3-binary32-quantizer-config"
  val predictionSchema =
    Sz3Binary32InterpolationPredictorContracts.resultSchema
  val resultSchema = "modularhwcomp.record.sz3-binary32-quantized-sample"

  val configPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    configSchema,
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("error_bound_bits", ScalarFormat.binary32)
    )
  )
  val predictionPayload: PayloadType.NumericRecord =
    Sz3Binary32InterpolationPredictorContracts.resultPayload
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
      NumericRecordField("frame_end", ScalarFormat.UInt(1))
    )
  )

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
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
    rounding = RoundingMode.NearestTiesEven,
    nan = NaNPolicy.PreservePayload,
    infinity = InfinityPolicy.Preserve,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
    overflow = OverflowPolicy.Reject,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.binary32,
    errorGuarantee = ErrorGuarantee.Absolute,
    errorBoundSource = Some(ErrorBoundSource.ConfigurationField(
      configSchema,
      "error_bound_bits"
    )),
    rejectEnforcement = Some(RejectEnforcement(
      statusOutput = Some("cfg_error"),
      fallback = Some(RejectFallback(
        "out",
        "modularhwcomp.fallback.exact-raw-sample"
      ))
    )),
    inputDomains = Vector(ScopedNumericInputDomain(
      NumericFieldReference("cfg", "error_bound_bits"),
      NumericInputDomain.PositiveFiniteNonzero
    ))
  )

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Proof-gated SZ3 binary32 linear quantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "cfg",
        direction = PortDirection.Input,
        payload = configPayload,
        semantics = configuration,
        description =
          "one frame-scoped binary32 absolute-error bound; only positive finite " +
            "nonzero normal or subnormal values configure the service"
      ),
      PortContract(
        name = "cfg_error",
        direction = PortDirection.Output,
        payload = PayloadType.Bits(4, BitOrder.LeastSignificantFirst),
        semantics = statusPulse,
        description =
          "UnsupportedConfig pulse for each rejected error-bound configuration"
      ),
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = predictionPayload,
        semantics = beatData,
        description =
          "one valid ordered SZ3 binary32 prediction; the quantizer owns exactly " +
            "one request through division, conversion, reconstruction, and proof"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one retained atomic result; nonzero indices carry an exactly proved " +
            "candidate satisfying abs(reconstructed-original)<=decoded(E), while " +
            "index zero preserves every original stored bit in unpredictable_bits; " +
            "malformed protocol records return a canonical invalid status result"
      )
    ),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.AbsoluteErrorBound(
      "abs(reconstructed-original) <= decoded(error_bound_bits)"
    ),
    maxOutputPerInput = Some(1),
    inverse = Some(ModuleIdentity.requireValid(
      "modularhwcomp.family.sz3.binary32-linear-reconstructor"
    )),
    reuseScope = ReuseScope.FamilyCore("sz3"),
    elaborationParameters = Vector.empty,
    numericOperationPolicy = Some(numericPolicy)
  )
}
