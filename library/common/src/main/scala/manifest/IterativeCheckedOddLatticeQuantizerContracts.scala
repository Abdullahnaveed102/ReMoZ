/*
 * ReMoZ | manifest | IterativeCheckedOddLatticeQuantizerContracts
 *
 * Native schema-1.7 contract for checked nearest odd-lattice quantization.
 * - Method: quantizer.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for checked nearest odd-lattice quantization. */
object IterativeCheckedOddLatticeQuantizerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.iterative-checked-odd-lattice-quantizer"
  )

  val requestSchema: String =
    "modularhwcomp.record.checked-odd-lattice-quantizer-request"
  val resultSchema: String =
    "modularhwcomp.record.checked-odd-lattice-quantizer-result"
  val streamStatusBits: Int = 4

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(
      // Chisel Bundle.elements exposes the physical aggregate order in reverse
      // declaration order; the contract records that wire order exactly.
      NumericRecordField("step", ScalarFormat.UInt(64)),
      NumericRecordField("radius", ScalarFormat.UInt(63)),
      NumericRecordField("base", ScalarFormat.SInt(64)),
      NumericRecordField("value", ScalarFormat.SInt(64))
    )
  )

  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("status", ScalarFormat.UInt(streamStatusBits)),
      NumericRecordField("reconstructed", ScalarFormat.SInt(64)),
      NumericRecordField("code", ScalarFormat.UInt(64)),
      NumericRecordField("success", ScalarFormat.UInt(1))
    )
  )

  private val beatData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  /** Parameterless contract for the physical one-in-flight iterative unit. */
  def quantizer: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Iterative checked nearest odd-lattice quantizer",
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
          "one bare ready/valid signed-64 value and base, UInt63 radius, and " +
            "UInt64 step; valid configuration requires nonzero odd step exactly " +
            "equal to 2*radius+1, and value-base is evaluated exactly in signed-65 " +
            "arithmetic and must be nonnegative; a valid request enters the reused " +
            "IterativeUnsignedDivider(64), while malformed configuration or a " +
            "negative delta selects a registered next-cycle failure; one request " +
            "may be in flight and there is no same-edge replacement"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = beatData,
        description =
          "one stable registered result per accepted request; valid requests " +
            "complete after exactly 64 one-bit restoring-divider iteration clocks; " +
            "with quotient q and remainder rem, rem<=radius rounds down to code=q " +
            "and rem>radius rounds up to checked code=q+1, with no midpoint tie " +
            "because step is odd; reconstruction forms product without a " +
            "multiplier as delta-rem or delta+(step-rem), requires product<=2^63-1, " +
            "and checks base+product in signed-65 before narrowing to signed-64; " +
            "success carries the exact selected code and representative; invalid " +
            "step/radius configuration returns UnsupportedConfig, negative delta " +
            "returns MalformedStream, and code, product, or final-add overflow " +
            "returns ArithmeticOverflow; every failure has success=false and " +
            "canonical-zero code and reconstructed; output remains bit-stable " +
            "under arbitrary backpressure, blocks new requests while reserved, and " +
            "cannot accept a replacement on the retirement edge; this standalone " +
            "service does not retain base or step in its result and therefore is " +
            "not directly connectable to the iterative reconstructor—the parent " +
            "scheduler must retain and explicitly join them; it has no inverse and " +
            "makes no whole-block proof, codec, format, or raw-fallback claim"
      )
    ),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.AbsoluteErrorBound("radius on success"),
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty,
    // Radius and checked status are fields of Data records. The current global
    // policy vocabulary cannot name that conditional shape without inventing
    // separate Configuration and Status ports, so the typed formulas govern.
    numericOperationPolicy = None
  )
}
