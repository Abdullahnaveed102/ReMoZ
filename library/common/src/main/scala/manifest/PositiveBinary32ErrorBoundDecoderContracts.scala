/*
 * ReMoZ | manifest | PositiveBinary32ErrorBoundDecoderContracts
 *
 * Native schema-1.6 contract for the positive-binary32 dyadic interpreter.
 * - Method: decoder.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.Binary32DyadicConstants

/**
  * Native schema-1.6 contract for the positive-binary32 dyadic interpreter.
  *
  * This adapter decodes one raw IEEE binary32 stored word into a checked,
  * canonical integer-coefficient/power-of-two representation.  It is only a
  * representation boundary: it is not a compressor, quantizer, error-bound
  * enforcer, or floating-point arithmetic operator.
  */
object PositiveBinary32ErrorBoundDecoderContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.positive-binary32-error-bound-decoder"
  )

  val resultSchema: String =
    "modularhwcomp.record.positive-binary32-canonical-dyadic-interpretation"

  val inputPayload: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary32,
    lanes = 1,
    envelope = ScalarEnvelope.BareDecoupled
  )

  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField(
        "coefficient",
        ScalarFormat.SInt(Binary32DyadicConstants.CoefficientBits)
      ),
      NumericRecordField(
        "binary_exponent",
        ScalarFormat.SInt(Binary32DyadicConstants.ExponentBits)
      )
    )
  )

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  /** Parameterless factory for the physically implemented decoder contract. */
  def decoder: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Checked positive binary32 canonical-dyadic interpreter",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = inputPayload,
        semantics = beatData,
        description =
          "one raw IEEE binary32 stored word per accepted ready/valid beat; " +
            "the word is interpreted structurally and no default, inferred, " +
            "or configured error bound is introduced"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one result beat for every accepted input beat; record is_valid is " +
            "distinct from the ready/valid transfer signal and is high exactly " +
            "for positive finite nonzero binary32 normals and subnormals; when " +
            "record is_valid is high, coefficient is positive and odd and the " +
            "input numeric value equals coefficient times two raised to " +
            "binary_exponent exactly; when record is_valid is low, coefficient " +
            "and binary_exponent are canonical zero; this interpretation does " +
            "not perform floating arithmetic, rounding, quantization, " +
            "compression, decompression, or establish a compression-error " +
            "guarantee"
      )
    ),
    stateScope = StateScope.Stateless,
    stallBehavior = StallBehavior.FullyStallable,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty,
    numericOperationPolicy = None
  )
}
