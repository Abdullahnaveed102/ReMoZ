/*
 * ReMoZ | manifest | EarlyTerminatingCheckedUnsignedProductToSigned64Contracts
 *
 * Native schema-1.6 contract for the exact early-terminating checked-product
 * implementation.
 * - Method: reconstructor.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native schema-1.6 contract for the exact early-terminating checked-product
  * implementation.  Its payloads are intentionally identical to the fixed-64
  * service; only the bounded latency policy differs.
  */
object EarlyTerminatingCheckedUnsignedProductToSigned64Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.early-terminating-checked-unsigned-product-to-signed64"
  )

  val requestPayload: PayloadType.NumericRecord =
    IterativeCheckedUnsignedProductToSigned64Contracts.requestPayload
  val resultPayload: PayloadType.NumericRecord =
    IterativeCheckedUnsignedProductToSigned64Contracts.resultPayload

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  def reconstructor: ModuleContract = ModuleContract(
    identity = identity,
    displayName =
      "Early-terminating checked unsigned product plus signed-64 base",
    schema = ContractSchema.moduleContract,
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
          "one bare ready/valid request for base plus code times step; base is " +
            "signed-64 and code/step are unsigned-64; step must be nonzero; " +
            "each accepted nonzero-step request executes exactly max(1, " +
            "bitLength(code)) one-bit shift/add iteration clocks, followed by " +
            "one registered final-validation clock; code zero therefore " +
            "executes one iteration, the maximum iteration count is 64, and " +
            "there is no combinational 64-by-64 multiplier; accepted step zero " +
            "skips iteration and selects the registered next-cycle " +
            "UnsupportedConfig result"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one stable registered ready/valid result for every accepted request; " +
            "a nonzero-step result becomes visible exactly max(1, " +
            "bitLength(code))+1 clocks after its request handshake, while step " +
            "zero becomes visible in the next registered result cycle; the " +
            "full mathematical unsigned product code*step must be at most " +
            "2^63-1, then signed-64 base and that nonnegative product are added " +
            "in signed-65 arithmetic and checked against [-2^63,2^63-1] before " +
            "narrowing; success carries the exact signed-64 value and Success; " +
            "product-cap or final-add failure carries canonical-zero value and " +
            "ArithmeticOverflow; step zero carries canonical-zero value and " +
            "UnsupportedConfig; a reserved result is bit-stable under arbitrary " +
            "backpressure, no second request is accepted while work or a result " +
            "is pending, and retirement cannot accept a replacement on the same " +
            "edge; latency depends only on the public code bit length; this " +
            "exact integer primitive has no inverse and makes no quantization, " +
            "compression, format, whole-block, or raw-fallback claim"
      )
    ),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty,
    numericOperationPolicy = None
  )
}
