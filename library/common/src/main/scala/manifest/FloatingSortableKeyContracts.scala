/*
 * ReMoZ | manifest | FloatingSortableKeyContracts
 *
 * Native contracts for the exact floating stored-bit/sortable-key boundary.
 * - Methods: keyFormat, encoder, decoder.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.FloatingSortableKey
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the exact floating stored-bit/sortable-key boundary.
  *
  * The key is a format-specific opaque representation, not a floating-point
  * value. These adapters perform no arithmetic, rounding, NaN policy, or
  * canonicalization; therefore a numeric-operation policy is neither needed
  * nor claimed.
  */
object FloatingSortableKeyContracts {
  val encoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.floating-sortable-key-encoder"
  )
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.floating-sortable-key-decoder"
  )

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  private def scalar(format: ScalarFormat): PayloadType.Scalar =
    PayloadType.Scalar(
      format,
      lanes = 1,
      envelope = ScalarEnvelope.BareDecoupled
    )

  /** Format-specific opaque key type used at both sides of a matching pair. */
  def keyFormat(format: ScalarFormat): ScalarFormat.Opaque =
    FloatingSortableKey.requireParameters(format).keyFormat

  /** Exact all-pattern source representation to sortable-key adapter. */
  def encoder(format: ScalarFormat): ModuleContract = {
    val parameters = FloatingSortableKey.requireParameters(format)
    ModuleContract(
      identity = encoderIdentity,
      displayName = "Exact floating stored bits to sortable key",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = scalar(parameters.sourceFormat),
          semantics = beatData,
          description =
            "one exact source-format stored-bit pattern; every finite, signed-zero, " +
              "subnormal, infinity, and NaN pattern belongs to the accepted domain"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = scalar(parameters.keyFormat),
          semantics = beatData,
          description =
            "same-transfer format-specific opaque key from an exact all-pattern " +
              "bijection; unsigned keys are monotonic for finite numeric values, " +
              "negative and positive zero remain distinct adjacent keys, and NaN " +
              "sign/payload bits reconstruct exactly, but this makes no NaN ordering, " +
              "IEEE totalOrder, comparison-policy, or floating-point arithmetic claim"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(decoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> parameters.sourceFormat.canonicalName
      )
    )
  }

  /** Exact sortable-key to original floating stored-bit representation adapter. */
  def decoder(format: ScalarFormat): ModuleContract = {
    val parameters = FloatingSortableKey.requireParameters(format)
    ModuleContract(
      identity = decoderIdentity,
      displayName = "Exact sortable key to floating stored bits",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = scalar(parameters.keyFormat),
          semantics = beatData,
          description =
            "one format-specific opaque key produced by the matching encoder; finite " +
              "keys preserve unsigned-key numeric monotonicity and the two signed-zero " +
              "keys remain distinct and adjacent"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = scalar(parameters.sourceFormat),
          semantics = beatData,
          description =
            "same-transfer exact reconstruction of every original stored-bit pattern, " +
              "including NaN sign/payload bits and distinct signed zeros; this inverse " +
              "performs no arithmetic or canonicalization and makes no NaN ordering, " +
              "IEEE totalOrder, or comparison-policy claim"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(encoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> parameters.sourceFormat.canonicalName
      )
    )
  }
}
