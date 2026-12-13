/*
 * ReMoZ | manifest | Binary32LinearQuantizationContracts
 * Native contracts for reusable signed linear quantization to Int64.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contracts for reusable signed linear quantization to Int64. */
object Binary32LinearQuantizationContracts {
  val quantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary32-linear-rna-quantizer")
  val dequantizerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.signed64-binary32-linear-dequantizer")

  private val beat = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Beat,
    OrderingSemantics.InOrder)

  val quantizerRequest: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-linear-rna-quantizer-request",
    Vector(
      NumericRecordField("coefficient_bits", ScalarFormat.binary32),
      NumericRecordField("quantum_bits", ScalarFormat.binary32)))
  val quantizerResult: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-linear-rna-quantizer-result",
    Vector(
      NumericRecordField("index_bits", ScalarFormat.SInt(64)),
      NumericRecordField("quotient_bits", ScalarFormat.binary32),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("division_exception_flags", ScalarFormat.UInt(5)),
      NumericRecordField("index_inexact", ScalarFormat.UInt(1))))
  val dequantizerRequest: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.signed64-binary32-linear-dequantizer-request",
    Vector(
      NumericRecordField("index_bits", ScalarFormat.SInt(64)),
      NumericRecordField("quantum_bits", ScalarFormat.binary32)))
  val dequantizerResult: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.signed64-binary32-linear-dequantizer-result",
    Vector(
      NumericRecordField("coefficient_bits", ScalarFormat.binary32),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))))

  private val acceptedInputs = Vector(
    ScopedNumericInputDomain(
      NumericFieldReference("in", "coefficient_bits"),
      NumericInputDomain.Finite),
    ScopedNumericInputDomain(
      NumericFieldReference("in", "quantum_bits"),
      NumericInputDomain.PositiveFiniteNonzero))

  val quantizer: ModuleContract = ModuleContract(
    identity = quantizerIdentity,
    displayName = "Binary32 linear nearest-away signed quantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, quantizerRequest, beat,
        "one finite binary32 coefficient and one positive finite nonzero " +
          "binary32 quantum; invalid domains produce one canonical invalid result"),
      PortContract(
        "out", PortDirection.Output, quantizerResult, beat,
        "one internally reserved result: quotient_bits is coefficient/quantum " +
          "correctly rounded nearest-even in binary32, index_bits is that " +
          "quotient rounded nearest/ties-away to signed-int64, and all status " +
          "fields remain stable under backpressure")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(dequantizerIdentity),
    reuseScope = ReuseScope.GenericPrimitive,
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
      overflow = OverflowPolicy.Reject,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "quotient_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback(
          "out", "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains = acceptedInputs)))

  val dequantizer: ModuleContract = ModuleContract(
    identity = dequantizerIdentity,
    displayName = "Signed-int64 binary32 linear dequantizer",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input, dequantizerRequest, beat,
        "one signed-int64 index and positive finite nonzero binary32 quantum"),
      PortContract(
        "out", PortDirection.Output, dequantizerResult, beat,
        "one binary32 coefficient computed by separately rounding the Int64 " +
          "conversion and its product with quantum nearest-even; status flags " +
          "combine both explicit arithmetic operations")),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(quantizerIdentity),
    reuseScope = ReuseScope.GenericPrimitive,
    numericOperationPolicy = Some(NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.ResultSignCanonicalExactZeroPositive,
      overflow = OverflowPolicy.ToInfinity,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.binary32,
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "coefficient_bits")),
      rejectEnforcement = Some(RejectEnforcement(fallback = Some(
        RejectFallback(
          "out", "modularhwcomp.fallback.canonical-zero-invalid-result")))),
      inputDomains = Vector(ScopedNumericInputDomain(
        NumericFieldReference("in", "quantum_bits"),
        NumericInputDomain.PositiveFiniteNonzero)))))
}
