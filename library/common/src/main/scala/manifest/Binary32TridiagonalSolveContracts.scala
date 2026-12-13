/*
 * ReMoZ | manifest | Binary32TridiagonalSolveContracts
 *
 * Strict native contract for the bounded reusable FP32 Thomas solver.
 * - Methods: order, row, solution.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Strict native contract for the bounded reusable FP32 Thomas solver. */
object Binary32TridiagonalSolveContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.binary32-tridiagonal-thomas-solve")
  def order(maxOrder: Int): PayloadType.NumericRecord = PayloadType.NumericRecord(
    s"modularhwcomp.record.binary32-tridiagonal-order-$maxOrder",
    Vector(NumericRecordField("order", ScalarFormat.UInt(
      math.max(1, chisel3.util.log2Ceil(maxOrder + 1))))))
  def row(maxOrder: Int): PayloadType.NumericRecord = PayloadType.NumericRecord(
    s"modularhwcomp.record.binary32-tridiagonal-row-$maxOrder",
    Vector(
      NumericRecordField("row_index", ScalarFormat.UInt(
        math.max(1, chisel3.util.log2Ceil(maxOrder)))),
      NumericRecordField("lower_bits", ScalarFormat.binary32),
      NumericRecordField("diagonal_bits", ScalarFormat.binary32),
      NumericRecordField("upper_bits", ScalarFormat.binary32),
      NumericRecordField("rhs_bits", ScalarFormat.binary32),
      NumericRecordField("last", ScalarFormat.UInt(1))))
  def solution(maxOrder: Int): PayloadType.NumericRecord = PayloadType.NumericRecord(
    s"modularhwcomp.record.binary32-tridiagonal-solution-$maxOrder",
    Vector(
      NumericRecordField("row_index", ScalarFormat.UInt(
        math.max(1, chisel3.util.log2Ceil(maxOrder)))),
      NumericRecordField("value_bits", ScalarFormat.binary32),
      NumericRecordField("last", ScalarFormat.UInt(1))))
  private val config = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val frame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  def service(maxOrder: Int): ModuleContract = {
    require(maxOrder >= 2)
    ModuleContract(
      identity = identity,
      displayName = "Bounded binary32 Thomas tridiagonal solver",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input, order(maxOrder), config,
          s"one runtime order in [2,$maxOrder] before each row frame"),
        PortContract(
          "in", PortDirection.Input, row(maxOrder), frame,
          "exactly order finite rows with contiguous indices, exact last, and " +
            "explicit lower, diagonal, upper, and RHS binary32 words"),
        PortContract(
          "out", PortDirection.Output, solution(maxOrder), frame,
          "exactly order indexed solution values in increasing row order after " +
            "the separately rounded Thomas forward and backward sweeps"),
        PortContract(
          "error", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.stream-status"), status,
          "one-cycle registered typed rejection for invalid order, malformed " +
            "row framing, zero/nonfinite pivots, or nonfinite arithmetic")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "architecture" -> "one-divider-one-multiplier-one-subtractor",
        "max-order" -> maxOrder.toString,
        "operation-order" -> "thomas-forward-then-backward",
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
          NumericFieldReference("out", "value_bits")),
        rejectEnforcement = Some(RejectEnforcement(
          statusOutput = Some("error"))),
        inputDomains = Vector(
          "lower_bits", "diagonal_bits", "upper_bits", "rhs_bits"
        ).map(field => ScopedNumericInputDomain(
          NumericFieldReference("in", field), NumericInputDomain.Finite)))))
  }
}
