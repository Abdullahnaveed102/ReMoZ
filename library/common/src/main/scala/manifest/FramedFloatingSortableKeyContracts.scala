/*
 * ReMoZ | manifest | FramedFloatingSortableKeyContracts
 *
 * Native contracts for exact sortable-key conversion on `SampleBeat` frames.
 * - Methods: keyFormat, encoder, decoder.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.FloatingSortableKey
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for exact sortable-key conversion on `SampleBeat` frames.
  *
  * The active payload is the contiguous prefix selected by `nSamples`.
  * Inactive input lanes are a canonical-zero precondition and inactive output
  * lanes are canonicalized to zero.  Counts and markers are preserved.  These
  * contracts deliberately make no frame-sequence, arithmetic, comparison,
  * total-order, rounding, or bounded-lossy claim.
  */
object FramedFloatingSortableKeyContracts {
  val encoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-floating-sortable-key-encoder"
  )
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-floating-sortable-key-decoder"
  )

  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )

  private def requireLanes(lanes: Int): Unit =
    require(lanes >= 1, "framed sortable-key lanes must be positive")

  private def scalar(
      format: ScalarFormat,
      lanes: Int
  ): PayloadType.Scalar = PayloadType.Scalar(
    format,
    lanes,
    ScalarEnvelope.FramedSampleBeat
  )

  def keyFormat(format: ScalarFormat): ScalarFormat.Opaque =
    FloatingSortableKey.requireParameters(format).keyFormat

  def encoder(format: ScalarFormat, lanes: Int): ModuleContract = {
    val parameters = FloatingSortableKey.requireParameters(format)
    requireLanes(lanes)
    ModuleContract(
      identity = encoderIdentity,
      displayName = "Exact framed floating stored bits to sortable keys",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = scalar(parameters.sourceFormat, lanes),
          semantics = frameData,
          description =
            "one framed SampleBeat whose active samples occupy the contiguous " +
              "low-index prefix selected by nSamples; nSamples must be in " +
              "[1, lanes] and every inactive input lane must be canonical zero"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = scalar(parameters.keyFormat, lanes),
          semantics = frameData,
          description =
            "the exact format-specific sortable key for every active sample, " +
              "with nSamples and both frame markers preserved and every " +
              "inactive output lane forced to canonical zero; this all-pattern " +
              "bijection performs no floating-point arithmetic, comparison, " +
              "NaN totalOrder, canonicalization, rounding, or lossy transform"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(decoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> parameters.sourceFormat.canonicalName,
        "lanes" -> lanes.toString
      ),
      numericOperationPolicy = None
    )
  }

  def decoder(format: ScalarFormat, lanes: Int): ModuleContract = {
    val parameters = FloatingSortableKey.requireParameters(format)
    requireLanes(lanes)
    ModuleContract(
      identity = decoderIdentity,
      displayName = "Exact framed sortable keys to floating stored bits",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = scalar(parameters.keyFormat, lanes),
          semantics = frameData,
          description =
            "one framed sortable-key SampleBeat whose active keys occupy the " +
              "contiguous low-index prefix selected by nSamples; nSamples must " +
              "be in [1, lanes] and every inactive input lane must be canonical zero"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = scalar(parameters.sourceFormat, lanes),
          semantics = frameData,
          description =
            "the exact reconstructed stored-bit pattern for every active key, " +
              "including signed zeros and NaN sign/payload bits, with nSamples " +
              "and both frame markers preserved and every inactive output lane " +
              "forced to canonical zero; this inverse performs no arithmetic, " +
              "comparison, NaN totalOrder, canonicalization, rounding, or lossy transform"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(encoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> parameters.sourceFormat.canonicalName,
        "lanes" -> lanes.toString
      ),
      numericOperationPolicy = None
    )
  }
}
