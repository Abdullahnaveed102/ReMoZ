/*
 * ReMoZ | manifest | Binary32LinearCombinationContracts
 *
 * Strict native contract for bounded ordered binary32 linear combinations.
 * - Methods: request, service.
 */

package modularhwcomp.manifest

import chisel3.util.log2Ceil
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contract for bounded ordered binary32 linear combinations. */
object Binary32LinearCombinationContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.binary32-linear-combination")

  def request(maxTerms: Int): PayloadType.NumericRecord = {
    val termFields = (0 until maxTerms).flatMap { index =>
      Vector(
        NumericRecordField(
          s"value_${index}_bits", ScalarFormat.binary32),
        NumericRecordField(
          s"coefficient_${index}_bits", ScalarFormat.binary32))
    }
    PayloadType.NumericRecord(
      s"modularhwcomp.record.binary32-linear-combination-$maxTerms-request",
      Vector(NumericRecordField(
        "n_terms",
        ScalarFormat.UInt(math.max(1, log2Ceil(maxTerms + 1))))) ++
        termFields ++
        Vector(NumericRecordField(
          "final_scale_bits", ScalarFormat.binary32)))
  }

  val result: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.binary32-linear-combination-result",
    Vector(
      NumericRecordField("stored_bits", ScalarFormat.binary32),
      NumericRecordField("is_valid", ScalarFormat.UInt(1)),
      NumericRecordField("exception_flags", ScalarFormat.UInt(5))))

  private val beat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)

  def service(maxTerms: Int): ModuleContract = {
    require(maxTerms >= 2)
    val numericDomains = (0 until maxTerms).flatMap { index =>
      Vector(
        ScopedNumericInputDomain(
          NumericFieldReference("in", s"value_${index}_bits"),
          NumericInputDomain.Finite),
        ScopedNumericInputDomain(
          NumericFieldReference("in", s"coefficient_${index}_bits"),
          NumericInputDomain.Finite))
    }.toVector :+ ScopedNumericInputDomain(
      NumericFieldReference("in", "final_scale_bits"),
      NumericInputDomain.Finite)

    ModuleContract(
      identity = identity,
      displayName = "Bounded ordered binary32 linear combination",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, request(maxTerms), beat,
          s"one request with n_terms in [1,$maxTerms], finite active value " +
            "and coefficient fields, finite final scale, and canonical +0 in " +
            "every inactive value and coefficient lane"),
        PortContract(
          "out", PortDirection.Output, result, beat,
          "the exact stored-bit result of separately nearest-even term " +
            "multiplications, left-to-right additions, and final scaling; no " +
            "FMA contraction or reassociation is permitted")),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "architecture" -> "one-iterative-multiplier-one-iterative-adder",
        "max-terms" -> maxTerms.toString,
        "operation-order" ->
          "indexed-products-left-to-right-sum-final-scale",
        "working-format" -> ScalarFormat.binary32.canonicalName),
      numericOperationPolicy = Some(NumericOperationPolicy(
        rounding = RoundingMode.NearestTiesEven,
        nan = NaNPolicy.Reject,
        infinity = InfinityPolicy.Reject,
        subnormal = SubnormalPolicy.PreserveGradual,
        signedZero = SignedZeroPolicy.PreserveDistinct,
        overflow = OverflowPolicy.Reject,
        comparison = ComparisonPolicy.NotApplicable,
        intermediateFormat = ScalarFormat.binary32,
        errorGuarantee = ErrorGuarantee.CorrectlyRounded,
        correctlyRoundedDestination = Some(
          NumericFieldReference("out", "stored_bits")),
        rejectEnforcement = Some(RejectEnforcement(fallback = Some(
          RejectFallback(
            "out", "modularhwcomp.fallback.canonical-zero-invalid-result")))),
        inputDomains = numericDomains)))
  }
}
