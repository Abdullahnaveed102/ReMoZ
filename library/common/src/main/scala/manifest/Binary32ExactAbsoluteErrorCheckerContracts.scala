/*
 * ReMoZ | manifest | Binary32ExactAbsoluteErrorCheckerContracts
 *
 * Native schema-1.7 contract for one exact binary32 absolute-error proof request.
 * - Method: checker.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.7 contract for one exact binary32 absolute-error proof
  * request.
  *
  * The checker is modeled as a one-in-flight proof service rather than a data
  * transform.  It evaluates a caller-supplied original/reconstructed pair and
  * E, but it does not quantize, reconstruct, compress, or establish that an
  * enclosing block or codec obeys an error policy.
  */
object Binary32ExactAbsoluteErrorCheckerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.proof.binary32-exact-absolute-error-checker"
  )

  val requestSchema: String =
    "modularhwcomp.record.binary32-exact-absolute-error-check-request"
  val resultSchema: String =
    "modularhwcomp.record.binary32-exact-absolute-error-proof-result"

  // StreamStatus currently has eleven encodings and is physically four bits.
  // The dedicated native-contract test locks this width against the RTL type.
  val streamStatusBits: Int = 4

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(
      NumericRecordField("original_bits", ScalarFormat.binary32),
      NumericRecordField("reconstructed_bits", ScalarFormat.binary32),
      NumericRecordField("error_bound_bits", ScalarFormat.binary32)
    )
  )

  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("proof_valid", ScalarFormat.UInt(1)),
      NumericRecordField("pass", ScalarFormat.UInt(1)),
      NumericRecordField("status", ScalarFormat.UInt(streamStatusBits))
    )
  )

  private val proofRequest = PortSemantics(
    role = PortRole.Metadata,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )
  private val proofResult = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  /** Exact field-scoped predicate semantics of the five-limb proof service. */
  val numericPolicy: NumericOperationPolicy = NumericOperationPolicy(
    rounding = RoundingMode.Exact,
    nan = NaNPolicy.Reject,
    infinity = InfinityPolicy.Reject,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.Reject,
    overflow = OverflowPolicy.NotApplicable,
    comparison = ComparisonPolicy.DecodedNumericOrder,
    intermediateFormat = ScalarFormat.Fixed(320, 149, signed = false),
    errorGuarantee = ErrorGuarantee.PredicateExact,
    rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("out"))),
    inputDomains = Vector(
      ScopedNumericInputDomain(
        NumericFieldReference("in", "original_bits"),
        NumericInputDomain.Finite
      ),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "reconstructed_bits"),
        NumericInputDomain.Finite
      ),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "error_bound_bits"),
        NumericInputDomain.PositiveFiniteNonzero
      )
    ),
    predicateResult = Some(PredicateResultReference(
      proofValid = NumericFieldReference("out", "proof_valid"),
      predicate = NumericFieldReference("out", "pass"),
      status = NumericFieldReference("out", "status")
    ))
  )

  /** Parameterless factory for the physically implemented proof checker. */
  def checker: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Exact binary32 absolute-error predicate checker",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 2),
    category = ModuleCategory.ProtocolController,
    interfaceProfile = InterfaceProfile.ProtocolControl,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = requestPayload,
        semantics = proofRequest,
        description =
          "one atomic proof request: original_bits and reconstructed_bits must " +
            "each be an IEEE binary32 finite value of either sign, including zeros and subnormals; " +
            "error_bound_bits must be a positive finite nonzero IEEE binary32 " +
            "value and may be normal or subnormal; invalid E takes precedence " +
            "over invalid operands; the five-limb evaluation alternates one " +
            "registered limb-generation clock and one arithmetic/comparison " +
            "clock per limb for exactly ten busy clocks; no second request is " +
            "accepted during evaluation or while its result is pending, and result " +
            "retirement cannot accept a replacement request in the same cycle"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = proofResult,
        description =
          "one stable backpressured result for every accepted request; for " +
            "in-domain inputs, proof_valid is true and pass is the exact " +
            "predicate abs(decoded(original_bits)-decoded(reconstructed_bits)) " +
            "less than or equal to decoded(error_bound_bits), with Success " +
            "when true and ErrorBoundViolation when false; invalid E produces " +
            "proof_valid=false, pass=false, UnsupportedConfig; valid E with a " +
            "non-finite operand produces proof_valid=false, pass=false, " +
            "MalformedStream; defensive InternalError likewise has both flags " +
            "false; this per-request proof performs no host floating-point " +
            "operation or rounding and is not a quantizer, reconstruction " +
            "stage, compressor, decompressor, whole-block proof, or independent " +
            "absolute-error compression guarantee"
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
