/*
 * ReMoZ | manifest | IterativeCheckedUnsignedProductToSigned64Contracts
 *
 * Describe the checked iterative integer inverse.
 * - Bind the reconstructor to its signed 64-bit result type.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native schema-1.6 contract for the checked iterative integer inverse
  * arithmetic primitive `base + code * step`.
  *
  * This is a one-request arithmetic service, not a codec or a stand-alone
  * error-bound stage. Its checked status is carried in the same physical
  * Decoupled result record as its canonical value.
  */
object IterativeCheckedUnsignedProductToSigned64Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.iterative-checked-unsigned-product-to-signed64"
  )

  val requestSchema: String =
    "modularhwcomp.record.checked-unsigned-product-to-signed64-request"
  val resultSchema: String =
    "modularhwcomp.record.checked-unsigned-product-to-signed64-result"

  // StreamStatus currently has eleven encodings and is physically four bits.
  val streamStatusBits: Int = 4

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(
      NumericRecordField("base", ScalarFormat.SInt(64)),
      NumericRecordField("code", ScalarFormat.UInt(64)),
      NumericRecordField("step", ScalarFormat.UInt(64))
    )
  )

  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("success", ScalarFormat.UInt(1)),
      NumericRecordField("value", ScalarFormat.SInt(64)),
      NumericRecordField("status", ScalarFormat.UInt(streamStatusBits))
    )
  )

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  /** Parameterless contract for the physically implemented iterative unit. */
  def reconstructor: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Iterative checked unsigned product plus signed-64 base",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 1),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = requestPayload,
        semantics = beatData,
        description =
          "one bare ready/valid request for the mathematical expression base " +
            "plus code times step, with one signed-64 base and full-width " +
            "unsigned-64 code and step; step must be nonzero; each accepted " +
            "nonzero-step request reserves the unit for exactly 64 one-bit " +
            "shift/add iteration clocks with no combinational 64-by-64 " +
            "multiplier, followed by one registered final-validation clock; " +
            "accepted step zero skips iteration and selects " +
            "the registered next-cycle UnsupportedConfig result"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one stable registered ready/valid result for every accepted request; " +
            "a nonzero-step result becomes visible exactly 65 clocks after its " +
            "request handshake, while step zero becomes visible in the next " +
            "registered result cycle; the full mathematical unsigned product " +
            "code*step must be at most 2^63-1, then signed-64 base and that " +
            "nonnegative product are added in signed-65 arithmetic and checked " +
            "against [-2^63,2^63-1] before narrowing; success=true carries the " +
            "exact signed-64 value with Success status; product-cap or final-add " +
            "failure carries success=false, canonical-zero value, and " +
            "ArithmeticOverflow; step zero carries success=false, canonical-zero " +
            "value, and UnsupportedConfig; a reserved result remains bit-stable " +
            "under arbitrary backpressure, no second request is accepted while " +
            "iteration or a result is pending, and result retirement cannot " +
            "accept a replacement request on the same edge; this checked integer " +
            "operation has no inverse and makes no quantization-error, absolute- " +
            "or relative-error, ULP-bound, compression, decompression, format, " +
            "whole-block proof, or raw-fallback claim"
      )
    ),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty,
    // The checked failure status is embedded in the data result rather than a
    // separate Status-role port. The current numeric-policy reject-enforcement
    // vocabulary cannot describe that physical shape, so no broader policy is
    // invented; the typed request/result semantics above are authoritative.
    numericOperationPolicy = None
  )
}
