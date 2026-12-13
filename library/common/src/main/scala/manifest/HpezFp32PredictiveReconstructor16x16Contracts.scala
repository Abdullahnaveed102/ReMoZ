/*
 * ReMoZ | manifest | HpezFp32PredictiveReconstructor16x16Contracts
 *
 * Strict public boundary for the complete HPEZ Q2 predictive inverse.
 * - Methods: service, implementation.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict public boundary for the complete HPEZ Q2 predictive inverse. */
object HpezFp32PredictiveReconstructor16x16Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-predictive-reconstructor-16x16")
  val configSchema =
    "modularhwcomp.record.hpez-fp32-q2-reconstructor-config-16x16"

  val configPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    configSchema,
    Vector(NumericRecordField("frame_id", ScalarFormat.UInt(16))) ++
      (1 to 4).map(level => NumericRecordField(
        "level_" + level + "_error_bound_bits", ScalarFormat.binary64)) ++
      Vector(NumericRecordField(
        "unpredictable_count", ScalarFormat.UInt(9))))

  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private val error = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.Unordered)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  val service: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "HPEZ Q2 FP32 16x16 predictive reconstructor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.BitstreamEntropy,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "config", PortDirection.Input, configPayload, configuration,
        "one frame id, the exact four positive finite binary64 level bounds " +
          "from compression, and the exact 1..256 ordered raw-side count"),
      PortContract(
        "indices", PortDirection.Input,
        MsbHuffmanContracts.entropySymbolFrame(
          symbolBits = 16, maxFrameSymbols = 256),
        frame,
        "exactly 256 HPEZ quantization indices: raw anchor first and the 255 " +
          "official Q2 visits after it; index zero consumes one side word"),
      PortContract(
        "unpredictable", PortDirection.Input,
        DenseSideContracts.sidePayload(32), beat,
        "the exact ordered raw binary32 words for all zero indices, including " +
          "the mandatory address-zero anchor"),
      PortContract(
        "out", PortDirection.Output,
        PayloadType.Scalar(
          ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat),
        frame,
        "exactly 256 reconstructed binary32 samples in natural row-major " +
          "order after all dependency-ordered writes commit"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"), error,
        "one invalid-configuration, malformed-stream, protocol, or arithmetic " +
          "fault; an errored partial frame must be discarded"),
      PortContract(
        "busy", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.busy-flag"), status,
        "high from accepted configuration through output and scratchpad release")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(256),
    inverse = Some(HpezFp32PredictiveFrontEnd16x16Contracts.identity),
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-q2-interpolation-reconstruction",
      "extent" -> "16x16",
      "input-boundary" -> "ordered-index-plus-raw-side-stream",
      "output-order" -> "natural-row-major",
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
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "samples")),
      rejectEnforcement = Some(RejectEnforcement(
        statusOutput = Some("error"))),
      inputDomains = (1 to 4).map(level => ScopedNumericInputDomain(
        NumericFieldReference(
          "config", "level_" + level + "_error_bound_bits"),
        NumericInputDomain.PositiveFiniteNonzero)).toVector)))
}

/** Native reusable-module graph instantiated by the predictive inverse. */
object HpezFp32PredictiveReconstructor16x16InstanceGraphs {
  val serviceIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-predictive-reconstructor-16x16-service")
  val implementationIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-predictive-reconstructor-16x16-implementation")

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def service:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    ModuleInstanceGraph.build(
      serviceIdentity,
      Vector(entry(
        "reconstructor",
        HpezFp32PredictiveReconstructor16x16Contracts.service)),
      Vector.empty)

  /**
    * Parent-controlled record construction (visit to gather, gather to
    * predictor, and joined atom plus prediction to reconstruction) is not
    * misreported as a direct native edge.
    */
  def implementation:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val sentinel = entry(
      "sentinel-adapter",
      SentinelEntropySymbolToDenseSideBeatContracts.adapter(
        symbolBits = 16, maxFrameSymbols = 256, sideSentinel = 0))
    val joiner = entry(
      "dense-side-joiner", DenseSideContracts.joiner(16, 32))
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
    val reconstruction = entry(
      "linear-reconstruction",
      HpezBinary32LinearReconstructorContracts.service)

    ModuleInstanceGraph.build(
      implementationIdentity,
      Vector(
        sentinel, joiner, scratchpad, traversal, gatherer, predictor,
        reconstruction),
      Vector(
        ModuleInstanceEdge(
          sentinel.identity, "out", joiner.identity, "dense"),
        ModuleInstanceEdge(
          gatherer.identity, "read_request",
          scratchpad.identity, "read_request"),
        ModuleInstanceEdge(
          scratchpad.identity, "read_response",
          gatherer.identity, "read_response")))
  }
}
