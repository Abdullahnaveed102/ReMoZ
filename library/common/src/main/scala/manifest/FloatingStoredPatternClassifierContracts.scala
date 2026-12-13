/*
 * ReMoZ | manifest | FloatingStoredPatternClassifierContracts
 *
 * Native contract for exact classification of selected floating stored bits.
 * - Methods: classificationPayload, classifier.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.FloatingStoredPatternClassifier
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contract for exact classification of selected floating stored bits.
  *
  * This adapter preserves the raw stored pattern and reports structural IEEE
  * fields only. It performs no floating-point arithmetic, comparison,
  * ordering, canonicalization, or lossy conversion, so it has no numeric-
  * operation policy and no inverse claim.
  */
object FloatingStoredPatternClassifierContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.floating-stored-pattern-classifier"
  )

  val classificationSchema: String =
    "modularhwcomp.record.floating-stored-pattern-classification"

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

  /** Exact physical record emitted for one supported source format. */
  def classificationPayload(format: ScalarFormat): PayloadType.NumericRecord = {
    val source =
      FloatingStoredPatternClassifier.requireParameters(format).sourceFormat
    PayloadType.NumericRecord(
      classificationSchema,
      Vector(
        NumericRecordField("stored_bits", source),
        NumericRecordField("sign", ScalarFormat.UInt(1)),
        NumericRecordField("is_zero", ScalarFormat.UInt(1)),
        NumericRecordField("is_subnormal", ScalarFormat.UInt(1)),
        NumericRecordField("is_normal", ScalarFormat.UInt(1)),
        NumericRecordField("is_infinity", ScalarFormat.UInt(1)),
        NumericRecordField("is_quiet_nan", ScalarFormat.UInt(1)),
        NumericRecordField("is_signaling_nan", ScalarFormat.UInt(1))
      )
    )
  }

  /** Exact one-beat stored-pattern classifier. */
  def classifier(format: ScalarFormat): ModuleContract = {
    val parameters = FloatingStoredPatternClassifier.requireParameters(format)
    ModuleContract(
      identity = identity,
      displayName = "Exact floating stored-pattern classifier",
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
            "one source-format raw stored-bit pattern; every input bit is " +
              "preserved unchanged in the output stored_bits field"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = classificationPayload(parameters.sourceFormat),
          semantics = beatData,
          description =
            "one producer-qualified record whose stored_bits field preserves " +
              "the raw input bits exactly; the seven classification outputs " +
              "consist of the sign attribute plus six mutually exclusive and " +
              "exhaustive magnitude-class flags: zero, subnormal, normal, " +
              "infinity, quiet-NaN, and signaling-NaN; sign is orthogonal to " +
              "those six flags; the quiet bit is the most-significant bit of " +
              "the fraction; sign and all six flags are producer-qualified by " +
              "out.valid and must not be consumed when out.valid is low; this " +
              "stored-pattern classification makes no floating-point arithmetic, " +
              "comparison, ordering, canonicalization, or lossy-compression claim"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> parameters.sourceFormat.canonicalName
      ),
      numericOperationPolicy = None
    )
  }
}
