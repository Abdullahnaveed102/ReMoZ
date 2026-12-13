/*
 * ReMoZ | manifest | SperrCdf97Contracts
 *
 * Strict reciprocal contracts for the selected SPERR CDF9/7 schedules.
 * - Methods: roundTrip16, roundTrip2D.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict reciprocal contracts for the selected SPERR CDF9/7 schedules. */
object SperrCdf97Contracts {
  val forward16Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary64-cdf97-forward16")
  val inverse16Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary64-cdf97-inverse16")
  val forward2DIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary64-cdf97-forward2d16x16")
  val inverse2DIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.sperr.binary64-cdf97-inverse2d16x16")
  val roundTrip16Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sperr-binary64-cdf97-vector16-roundtrip")
  val roundTrip2DIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sperr-binary64-cdf97-tile16x16-roundtrip")

  val samples: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary64, lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat)
  val status: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.stream-status")
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val numericPolicy = NumericOperationPolicy(
    rounding = RoundingMode.NearestTiesEven,
    nan = NaNPolicy.Reject,
    infinity = InfinityPolicy.Reject,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.ToInfinity,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.binary64,
    errorGuarantee = ErrorGuarantee.CorrectlyRounded,
    rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("error"))),
    correctlyRoundedDestination = Some(
      NumericFieldReference("out", "samples")),
    inputDomains = Vector(ScopedNumericInputDomain(
      NumericFieldReference("in", "samples"), NumericInputDomain.Finite)))

  private def transform(
      identity: ModuleIdentity,
      inverseIdentity: ModuleIdentity,
      displayName: String,
      dimensions: String,
      schedule: String,
      samplesPerFrame: Int): ModuleContract = ModuleContract(
    identity = identity,
    displayName = displayName,
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, samples, frameData,
        s"exactly $samplesPerFrame finite binary64 values with one active lane " +
          "and exact first/last markers"),
      PortContract(
        "out", PortDirection.Output, samples, frameData,
        s"exactly $samplesPerFrame binary64 values after the separately rounded " +
          s"SPERR v0.8.5 $schedule operation sequence"),
      PortContract(
        "error", PortDirection.Output, status, frameStatus,
        "one-cycle ProtocolViolation for an invalid lane count, frame marker, " +
          "NaN, or infinity; the partial frame is aborted")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(inverseIdentity),
    reuseScope = ReuseScope.FamilyCore("sperr"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "coefficient-set" -> "sperr-v0.8.5-cdf97",
      "dimensions" -> dimensions,
      "sample-count" -> samplesPerFrame.toString,
      "schedule" -> schedule,
      "working-format" -> ScalarFormat.binary64.canonicalName),
    numericOperationPolicy = Some(numericPolicy))

  val forward16: ModuleContract = transform(
    forward16Identity, inverse16Identity,
    "SPERR binary64 CDF9/7 forward vector16",
    "16", "gather-alpha-beta-gamma-delta-scale", 16)
  val inverse16: ModuleContract = transform(
    inverse16Identity, forward16Identity,
    "SPERR binary64 CDF9/7 inverse vector16",
    "16", "inverse-scale-delta-gamma-beta-alpha-scatter", 16)
  val forward2D: ModuleContract = transform(
    forward2DIdentity, inverse2DIdentity,
    "SPERR binary64 CDF9/7 forward tile16x16",
    "16x16", "rows-then-columns", 256)
  val inverse2D: ModuleContract = transform(
    inverse2DIdentity, forward2DIdentity,
    "SPERR binary64 CDF9/7 inverse tile16x16",
    "16x16", "columns-then-rows", 256)

  private def graph(
      identity: ModuleIdentity,
      forward: ModuleContract,
      inverse: ModuleContract
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forwardEntry = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("forward", forward), forward)
    val inverseEntry = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("inverse", inverse), inverse)
    ModuleInstanceGraph.build(
      identity,
      Vector(forwardEntry, inverseEntry),
      Vector(ModuleInstanceEdge(
        forwardEntry.identity, "out", inverseEntry.identity, "in")))
  }

  def roundTrip16: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    graph(roundTrip16Identity, forward16, inverse16)
  def roundTrip2D: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    graph(roundTrip2DIdentity, forward2D, inverse2D)
}
