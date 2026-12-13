/*
 * ReMoZ | manifest | Signed64DyadicToBinary32RneContracts
 *
 * Native schema-1.7 contract for the signed-64 dyadic to binary32 RNE representation
 * converter.
 * - Method: converter.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.7 contract for the signed-64 dyadic to binary32 RNE
  * representation converter.
  *
  * The primitive implements one fully specified representation mapping. It is
  * neither a codec nor a stand-alone error-bound checker: a proof-gated parent
  * must decide whether a reconstructed value satisfies any application error
  * bound and must retain any raw fallback artifact.
  */
object Signed64DyadicToBinary32RneContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.signed64-dyadic-to-binary32-rne"
  )

  val requestSchema: String =
    "modularhwcomp.record.signed64-dyadic-to-binary32-rne-request"
  val resultSchema: String =
    "modularhwcomp.record.signed64-dyadic-to-binary32-rne-result"

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(
      NumericRecordField("coefficient", ScalarFormat.SInt(64)),
      NumericRecordField("scale", ScalarFormat.SInt(9))
    )
  )

  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("stored_bits", ScalarFormat.binary32),
      NumericRecordField("classification", ScalarFormat.UInt(2))
    )
  )

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  /** Exact prescribed rounding semantics; this is not a finite-result ULP bound. */
  val numericPolicy: NumericOperationPolicy = NumericOperationPolicy(
    rounding = RoundingMode.NearestTiesEven,
    nan = NaNPolicy.NotApplicable,
    infinity = InfinityPolicy.NotApplicable,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.ResultSignCanonicalExactZeroPositive,
    overflow = OverflowPolicy.ToInfinity,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.SInt(64),
    errorGuarantee = ErrorGuarantee.CorrectlyRounded,
    correctlyRoundedDestination = Some(
      NumericFieldReference("out", "stored_bits")
    )
  )

  /** Parameterless contract for the physically implemented converter. */
  def converter: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Signed-64 dyadic to binary32 nearest-ties-even converter",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 2),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = requestPayload,
        semantics = beatData,
        description =
          "one bare ready/valid request representing the exact mathematical " +
            "value coefficient times two raised to scale; coefficient is the " +
            "complete signed-64 domain [-2^63,2^63-1] and scale is the complete " +
            "signed-nine-bit domain [-256,255]; the six-stage pipeline accepts " +
            "one request on every advancing clock, but globally stalls and " +
            "deasserts ready while a valid final result is backpressured"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one registered bare ready/valid result for every accepted request; " +
            "stored_bits is the exact IEEE binary32 round-to-nearest, " +
            "ties-to-even representation of the mathematical dyadic value, " +
            "including gradual underflow to a subnormal or signed zero and " +
            "overflow to signed infinity; coefficient zero maps to positive " +
            "zero; classification encodes Zero=0, Subnormal=1, " +
            "FiniteNormal=2, or Infinity=3, and no request can produce a NaN; " +
            "six registered stages hold up to six ordered requests, every " +
            "reserved stage and the final result remain stable under arbitrary " +
            "output backpressure, an accepted request reaches the output after " +
            "six advancing clocks, and a result may retire while a replacement " +
            "request is accepted in the same cycle; this exact prescribed RNE " +
            "mapping is not exact-value preservation and makes no independent " +
            "absolute-error or relative-error claim, and no unconditional " +
            "finite ULP-distance claim for infinity results; it makes no " +
            "quantization, compression, decompression, or raw-fallback claim"
      )
    ),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty,
    numericOperationPolicy = Some(numericPolicy)
  )
}
