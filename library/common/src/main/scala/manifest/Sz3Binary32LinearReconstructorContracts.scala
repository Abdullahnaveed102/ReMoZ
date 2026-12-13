/*
 * ReMoZ | manifest | Sz3Binary32LinearReconstructorContracts
 * Native schema-1.7 contract for the SZ3 binary32 quantization inverse.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for the SZ3 binary32 quantization inverse. */
object Sz3Binary32LinearReconstructorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sz3.binary32-linear-reconstructor"
  )
  val recoverySchema = "modularhwcomp.record.sz3-binary32-recovery-sample"
  val resultSchema = "modularhwcomp.record.sz3-binary32-reconstructed-sample"

  val configPayload: PayloadType.NumericRecord =
    Sz3Binary32LinearQuantizerContracts.configPayload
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
      NumericRecordField("frame_end", ScalarFormat.UInt(1))
    )
  )
  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("reconstructed_bits", ScalarFormat.binary32),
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
    errorGuarantee = ErrorGuarantee.CorrectlyRounded,
    correctlyRoundedDestination = Some(
      NumericFieldReference("out", "reconstructed_bits")
    ),
    rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("error"))),
    inputDomains = Vector(ScopedNumericInputDomain(
      NumericFieldReference("cfg", "error_bound_bits"),
      NumericInputDomain.PositiveFiniteNonzero
    ))
  )

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "SZ3 binary32 linear quantization reconstructor",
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
          "the same frame-scoped positive finite nonzero binary32 absolute-error " +
            "bound used by the matched forward quantizer"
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
        payload = recoveryPayload,
        semantics = beatData,
        description =
          "one ordered quantization record joined with the prediction regenerated " +
            "by inverse traversal; index zero permits any exact binary32 stored " +
            "pattern in unpredictable_bits, while each nonzero index requires a " +
            "finite prediction and canonical-zero unpredictable_bits"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one retained ordered result; index zero copies every unpredictable stored " +
            "bit exactly, including special IEEE encodings, while nonzero indices " +
            "apply the frozen two-stage RNE formula prediction + " +
            "RNE(binary32(2*(index-32768))*E); malformed or nonfinite predictable " +
            "results return a canonical invalid status record"
      ),
      PortContract(
        name = "error",
        direction = PortDirection.Output,
        payload = PayloadType.Bits(4, BitOrder.LeastSignificantFirst),
        semantics = PortSemantics(
          role = PortRole.Status,
          transfer = TransferProtocol.ValidPulse,
          boundary = BoundarySemantics.Beat,
          ordering = OrderingSemantics.InOrder
        ),
        description =
          "one diagnostic pulse for each malformed recovery record or nonfinite " +
            "predictable reconstruction; the paired out record remains the " +
            "durable backpressured terminal observation"
      )
    ),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(Sz3Binary32LinearQuantizerContracts.identity),
    reuseScope = ReuseScope.FamilyCore("sz3"),
    elaborationParameters = Vector.empty,
    numericOperationPolicy = Some(numericPolicy)
  )
}
