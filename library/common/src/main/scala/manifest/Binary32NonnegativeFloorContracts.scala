/*
 * ReMoZ | manifest | Binary32NonnegativeFloorContracts
 *
 * Native schema-1.7 contract for checked nonnegative binary32 floor.
 * - Methods: resultPayload, service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for checked nonnegative binary32 floor. */
object Binary32NonnegativeFloorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary32-nonnegative-floor"
  )
  val requestSchema: String =
    "modularhwcomp.record.binary32-nonnegative-floor-request"
  val resultSchema: String =
    "modularhwcomp.record.binary32-nonnegative-floor-result"

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(NumericRecordField("value", ScalarFormat.binary32))
  )

  def resultPayload(outputBits: Int): PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      resultSchema,
      Vector(
        NumericRecordField("value", ScalarFormat.UInt(outputBits)),
        NumericRecordField("is_valid", ScalarFormat.UInt(1)),
        NumericRecordField("inexact", ScalarFormat.UInt(1))
      )
    )

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  def service(outputBits: Int): ModuleContract = {
    require(outputBits >= 3 && outputBits <= 64)
    val policy = NumericOperationPolicy(
      rounding = RoundingMode.TowardZero,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback(
          "out",
          "modularhwcomp.fallback.canonical-zero-invalid-result"
        )
      ))),
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "value")
      ),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("in", "value"),
        NumericInputDomain.NonnegativeFinite
      ))
    )

    ModuleContract(
      identity = identity,
      displayName = "Checked nonnegative binary32 floor to unsigned integer",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = requestPayload,
          semantics = beatData,
          description =
            "one raw IEEE binary32 stored word; the accepted domain is any " +
              "finite numeric value greater than or equal to zero, including " +
              "positive subnormals and both zero encodings"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = resultPayload(outputBits),
          semantics = beatData,
          description =
            "one registered unsigned floor result; an accepted in-range input " +
              "sets is_valid and reports whether fractional information was " +
              "discarded, while negative nonzero, NaN, infinity, or unsigned " +
              "overflow returns is_valid=false, value=0, and inexact=false; " +
              "the complete result remains stable under backpressure"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = Vector(
        ElaborationParameterBinding("output-bits", outputBits.toString)
      ),
      numericOperationPolicy = Some(policy)
    )
  }
}
