/*
 * ReMoZ | manifest | HpezFp32PredictiveFrontEnd16x16Contracts
 *
 * Published boundary for the stateful HPEZ/QoZ 2.0 Q2 predictive front end.
 * - Methods: service, implementation.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Published boundary for the stateful HPEZ/QoZ 2.0 Q2 predictive front end.
  *
  * This is deliberately a pre-entropy service. It produces address-qualified
  * quantization records and reconstructed dependency values; it does not claim
  * to emit an interoperable HPEZ file until the entropy, side-stream, Zstd, and
  * container stages are connected and certified.
  */
object HpezFp32PredictiveFrontEnd16x16Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-predictive-front-end-16x16")
  val configSchema =
    "modularhwcomp.record.hpez-fp32-q2-front-end-config-16x16"
  val resultSchema =
    "modularhwcomp.record.hpez-fp32-q2-encoded-sample-16x16"

  val configPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    configSchema,
    Vector(NumericRecordField("frame_id", ScalarFormat.UInt(16))) ++
      (1 to 4).map(level => NumericRecordField(
        "level_" + level + "_error_bound_bits", ScalarFormat.binary64)))

  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("ordinal", ScalarFormat.UInt(8)),
      NumericRecordField("address", ScalarFormat.UInt(8)),
      NumericRecordField("level", ScalarFormat.UInt(3)),
      NumericRecordField("quant_index", ScalarFormat.UInt(16)),
      NumericRecordField("reconstructed_bits", ScalarFormat.binary32),
      NumericRecordField("unpredictable", ScalarFormat.UInt(1)),
      NumericRecordField("unpredictable_bits", ScalarFormat.binary32),
      NumericRecordField("arithmetic_exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("status", ScalarFormat.UInt(4)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))))

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val inputFrame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val addressedFrame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.ExplicitAddress)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.Unordered)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "HPEZ Q2 FP32 16x16 predictive front end",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "config", PortDirection.Input, configPayload, configuration,
        "one frame id and four positive finite nonzero binary64 absolute-error " +
          "bounds; fields level_1 through level_4 map to physical Vec lanes 0 through 3"),
      PortContract(
        "in", PortDirection.Input,
        PayloadType.Scalar(
          ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat),
        inputFrame,
        "exactly 256 finite binary32 samples in row-major 16x16 order with " +
          "canonical one-lane framing"),
      PortContract(
        "out", PortDirection.Output, resultPayload, addressedFrame,
        "exactly 256 stall-stable records: raw address-zero anchor followed by " +
          "the 255 official Q2 visits; ordinal gives stream order and address " +
          "selects the reconstructed dependency location"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), status,
        "UnsupportedConfig or ProtocolViolation pulse; an errored frame is " +
          "released and produces no further valid records")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.AbsoluteErrorBound(
      "anchor exact; every nonanchor reconstructed value differs from its " +
        "input by no more than the configured binary64 bound for its level"),
    maxOutputPerInput = Some(256),
    inverse = Some(ModuleIdentity.requireValid(
      "modularhwcomp.pipeline.hpez.fp32-q2-predictive-reconstructor-16x16")),
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-q2-interpolation-quantization",
      "extent" -> "16x16",
      "output-boundary" -> "address-qualified-pre-entropy-records",
      "reference-oracle" -> "hpez-fp32-2d-16x16-q2-abs",
      "visit-count" -> "255-plus-anchor"),
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.PreserveDistinct,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary64,
      errorGuarantee = ErrorGuarantee.Absolute,
      errorBoundSource = Some(ErrorBoundSource.ConfigurationField(
        configSchema, "level_1_error_bound_bits")),
      rejectEnforcement = Some(RejectEnforcement(
        statusOutput = Some("error"),
        fallback = Some(RejectFallback(
          "out", "modularhwcomp.fallback.hpez-exact-unpredictable-record")))),
      inputDomains =
        Vector(ScopedNumericInputDomain(
          NumericFieldReference("in", "samples"),
          NumericInputDomain.Finite)) ++
        (1 to 4).map(level => ScopedNumericInputDomain(
          NumericFieldReference(
            "config", "level_" + level + "_error_bound_bits"),
          NumericInputDomain.PositiveFiniteNonzero)))))
}

/** Native implementation graph for the published HPEZ predictive front end. */
object HpezFp32PredictiveFrontEnd16x16InstanceGraphs {
  val serviceIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-predictive-front-end-16x16-service")
  val implementationIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-predictive-front-end-16x16-implementation")

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def service:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    ModuleInstanceGraph.build(
      serviceIdentity,
      Vector(entry("front-end", HpezFp32PredictiveFrontEnd16x16Contracts.service)),
      Vector.empty)

  /**
    * Only physically direct compatible boundaries are edges. The HPEZ parent
    * translates traversal metadata into gather requests, gather results into
    * typed predictor requests, and quantizer results into scratchpad writes, so
    * those controlled record-construction boundaries are not misreported as
    * direct edges.
    */
  def implementation:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val scratchpad = entry(
      "scratchpad",
      FramedAddressedScratchpadContracts.scratchpadBlockRam(
        ScalarFormat.binary32, 256))
    val traversal = entry(
      "traversal", HpezFp32Traversal16x16Contracts.service)
    val gatherer = entry(
      "gatherer",
      AddressedStencilContextGathererContracts.gatherer(
        ScalarFormat.binary32,
        scheduleLength = 255,
        addressSpaceSize = 256,
        levelCount = 5,
        maxOperands = 6,
        kernelTagBits = 4))
    val predictor = entry(
      "predictor", HpezBinary32InterpolationPredictorContracts.service)
    val quantizer = entry(
      "quantizer", HpezBinary32LinearQuantizerContracts.service)

    ModuleInstanceGraph.build(
      implementationIdentity,
      Vector(scratchpad, traversal, gatherer, predictor, quantizer),
      Vector(
        ModuleInstanceEdge(
          gatherer.identity, "read_request",
          scratchpad.identity, "read_request"),
        ModuleInstanceEdge(
          scratchpad.identity, "read_response",
          gatherer.identity, "read_response"),
        ModuleInstanceEdge(
          predictor.identity, "out", quantizer.identity, "in")))
  }
}
