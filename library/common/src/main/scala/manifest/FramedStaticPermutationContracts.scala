/*
 * ReMoZ | manifest | FramedStaticPermutationContracts
 *
 * Native contract for exact fixed-size framed stored-word permutation.
 * - Method: permutation.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for exact fixed-size framed stored-word permutation. */
object FramedStaticPermutationContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.scheduling.framed-static-permutation")

  private val frame = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)

  def permutation(
      format: ScalarFormat,
      itemCount: Int,
      scheduleBinding: String): ModuleContract = {
    require(itemCount >= 2, "framed permutation needs at least two items")
    require(scheduleBinding != null && scheduleBinding.nonEmpty,
      "schedule binding must be explicit")
    val payload = PayloadType.Scalar(
      format, 1, ScalarEnvelope.FramedSampleBeat)

    ModuleContract(
      identity = identity,
      displayName = "Exact framed static stored-word permutation",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, payload, frame,
          "exactly " + itemCount +
            " one-active-lane SampleBeat transfers with canonical frame markers"),
        PortContract(
          "out", PortDirection.Output, payload, frame,
          "the same stored words emitted once each according to the complete " +
            "elaboration-bound output-position-to-input-address permutation; " +
            "no arithmetic, reinterpretation, or canonicalization is applied"),
        PortContract(
          "error", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.stream-status"), status,
          "ProtocolViolation pulse for a malformed count or frame marker")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(identity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> format.canonicalName,
        "item-count" -> itemCount.toString,
        "schedule-binding" -> scheduleBinding),
      numericOperationPolicy = None)
  }

  val mgardShuffle64: ModuleContract = permutation(
    ScalarFormat.binary32,
    64,
    "mgard-1.6.0-1d-64-natural-to-hierarchy")
  val mgardUnshuffle64: ModuleContract = permutation(
    ScalarFormat.binary32,
    64,
    "mgard-1.6.0-1d-64-hierarchy-to-natural")
}
