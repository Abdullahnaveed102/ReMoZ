/*
 * ReMoZ | manifest | IntegerArithmeticContracts
 *
 * Native typed contracts for reusable, integer-only arithmetic primitives.
 * - Methods: asymmetricUnsignedDivisionRequest, asymmetricUnsignedDivisionResult,
 *   unsignedDivisionRequest.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native typed contracts for reusable, integer-only arithmetic primitives. */
object IntegerArithmeticContracts {
  val unsignedDividerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.iterative-unsigned-divider"
  )
  val asymmetricUnsignedDividerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.iterative-asymmetric-unsigned-divider"
  )

  val asymmetricUnsignedDivisionRequestSchema: String =
    "modularhwcomp.record.asymmetric-unsigned-division-request"
  val asymmetricUnsignedDivisionResultSchema: String =
    "modularhwcomp.record.asymmetric-unsigned-division-result"

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )
  private val errorStatus = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ValidPulse,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  private def requireAsymmetricWidths(
      dividendBits: Int,
      divisorBits: Int
  ): Unit = {
    require(dividendBits >= divisorBits, "dividendBits must cover divisorBits")
    require(divisorBits >= 2, "divisorBits must be at least two")
    require(dividendBits <= 64, "dividendBits cannot exceed 64")
  }

  def asymmetricUnsignedDivisionRequest(
      dividendBits: Int,
      divisorBits: Int
  ): PayloadType.NumericRecord = {
    requireAsymmetricWidths(dividendBits, divisorBits)
    PayloadType.NumericRecord(
      asymmetricUnsignedDivisionRequestSchema,
      Vector(
        NumericRecordField("dividend", ScalarFormat.UInt(dividendBits)),
        NumericRecordField("divisor", ScalarFormat.UInt(divisorBits))
      )
    )
  }

  def asymmetricUnsignedDivisionResult(
      dividendBits: Int,
      divisorBits: Int
  ): PayloadType.NumericRecord = {
    requireAsymmetricWidths(dividendBits, divisorBits)
    PayloadType.NumericRecord(
      asymmetricUnsignedDivisionResultSchema,
      Vector(
        NumericRecordField("quotient", ScalarFormat.UInt(dividendBits)),
        NumericRecordField("remainder", ScalarFormat.UInt(divisorBits))
      )
    )
  }

  /** Equal-width view of the shared asymmetric request schema. */
  def unsignedDivisionRequest(width: Int): PayloadType.NumericRecord =
    asymmetricUnsignedDivisionRequest(width, width)

  /** Equal-width view of the shared asymmetric result schema. */
  def unsignedDivisionResult(width: Int): PayloadType.NumericRecord =
    asymmetricUnsignedDivisionResult(width, width)

  /**
    * Exact contract for [[modularhwcomp.quantization.IterativeUnsignedDivider]].
    *
    * The one-bit restoring schedule always performs exactly width iteration
    * clocks. The registered response cannot retire and accept its successor in
    * the same cycle, so with output ready the accepted-request initiation
    * interval is exactly width + 2 clocks.
    */
  def iterativeUnsignedDivider(width: Int = 32): ModuleContract = {
    require(
      width >= 2 && width <= 64,
      "IterativeUnsignedDivider width must be from 2 through 64"
    )
    val noStallInitiationInterval = width + 2

    ModuleContract(
      identity = unsignedDividerIdentity,
      displayName = "Iterative unsigned divider",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = unsignedDivisionRequest(width),
          semantics = beatData,
          description =
            s"ReadyValid unsigned $width-bit dividend and nonzero divisor; " +
              s"without output stalls the accepted-request initiation interval " +
              s"is exactly width + 2 = $noStallInitiationInterval clocks; " +
              "the unit reserves one request and has no same-cycle " +
              "result-to-request turnover"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = unsignedDivisionResult(width),
          semantics = beatData,
          description =
            s"exact unsigned $width-bit quotient and remainder for a nonzero " +
              "divisor; the registered result remains stable under arbitrary " +
              "output stalls, each of which delays the next request, and the " +
              "result retirement cycle cannot accept a replacement request"
        ),
        PortContract(
          name = "error",
          direction = PortDirection.Output,
          payload = PayloadType.Record("modularhwcomp.record.stream-status"),
          semantics = errorStatus,
          description =
            "next-cycle unbackpressured one-cycle ProtocolViolation for a " +
              "consumed divide-by-zero request; no result is produced, and a " +
              "clean request may be accepted during the error pulse"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "width" -> width.toString
      )
    )
  }

  /**
    * Exact contract for [[modularhwcomp.quantization.IterativeAsymmetricUnsignedDivider]].
    *
    * The arithmetic interpretation is deliberately restricted to unsigned
    * integers. `quotientBitsPerCycle` selects an implementation schedule but
    * does not alter the request/result bundle shape or encoded data.
    */
  def iterativeAsymmetricUnsignedDivider(
      dividendBits: Int = 64,
      divisorBits: Int = 32,
      quotientBitsPerCycle: Int = 1,
      enableEarlyExit: Boolean = false
  ): ModuleContract = {
    requireAsymmetricWidths(dividendBits, divisorBits)
    require(quotientBitsPerCycle >= 1, "quotientBitsPerCycle must be positive")
    require(
      dividendBits % quotientBitsPerCycle == 0,
      "quotientBitsPerCycle must divide dividendBits exactly"
    )
    require(
      quotientBitsPerCycle != 2 || dividendBits >= 3,
      "the two-bit quotient schedule requires dividendBits >= 3"
    )
    require(
      quotientBitsPerCycle != 3 || dividendBits >= 4,
      "the three-bit quotient schedule requires dividendBits >= 4"
    )

    ModuleContract(
      identity = asymmetricUnsignedDividerIdentity,
      displayName = "Iterative asymmetric unsigned divider",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract(
          name = "in",
          direction = PortDirection.Input,
          payload = asymmetricUnsignedDivisionRequest(dividendBits, divisorBits),
          semantics = beatData,
          description =
            s"unsigned $dividendBits-bit dividend and $divisorBits-bit nonzero divisor"
        ),
        PortContract(
          name = "out",
          direction = PortDirection.Output,
          payload = asymmetricUnsignedDivisionResult(dividendBits, divisorBits),
          semantics = beatData,
          description =
            s"exact $dividendBits-bit quotient and $divisorBits-bit remainder"
        ),
        PortContract(
          name = "error",
          direction = PortDirection.Output,
          payload = PayloadType.Record("modularhwcomp.record.stream-status"),
          semantics = errorStatus,
          description =
            "one-cycle protocol-violation pulse for a consumed divide-by-zero request"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical((Vector(
        "dividend-bits" -> dividendBits.toString,
        "divisor-bits" -> divisorBits.toString,
        "quotient-bits-per-cycle" -> quotientBitsPerCycle.toString
      ) ++ (if (enableEarlyExit) Vector(
        "early-exit-policy" -> "unsigned-identities-and-power-of-two"
      ) else Vector.empty)): _*)
    )
  }
}
