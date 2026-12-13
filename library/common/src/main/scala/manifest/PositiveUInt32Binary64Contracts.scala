/*
 * ReMoZ | manifest | PositiveUInt32Binary64Contracts
 *
 * Describe conversion between positive UInt32 bounds and binary64.
 * - The converted value is meaningful only while valid is asserted.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the checked positive-UInt32/binary64 representation
  * boundary used by SZ3 error-bound metadata.
  *
  * These modules are combinational checked conversions, not floating-point
  * arithmetic. Their data outputs are exact only while the same-cycle `valid`
  * level is high. A consumer that ignores `valid` can turn a rejected value
  * into a different accepted value, so reciprocal metadata below denotes only
  * the restricted positive-integral domain.
  */
object PositiveUInt32Binary64Contracts {
  val uint32ToBinary64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.positive-uint32-to-binary64"
  )
  val binary64ToUInt32Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.positive-binary64-to-uint32"
  )

  val conversionValidSchema: String =
    "modularhwcomp.record.numeric-conversion-valid"

  val uint32Payload: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.UInt(32),
    lanes = 1,
    envelope = ScalarEnvelope.BareCombinational
  )
  val binary64Payload: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary64,
    lanes = 1,
    envelope = ScalarEnvelope.BareCombinational
  )

  private val combinationalData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.Combinational,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )
  private val combinationalStatus = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.Combinational,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )
  private val conversionValid =
    PayloadType.Record(conversionValidSchema)

  /**
    * Exact UInt32-to-binary64 conversion on the nonzero UInt32 domain.
    *
    * Every accepted value fits within binary64's 53-bit significand without
    * rounding. Zero is rejected because the enclosing SZ3 contract requires a
    * strictly positive absolute-error bound.
    */
  val uint32ToBinary64: ModuleContract = ModuleContract(
    identity = uint32ToBinary64Identity,
    displayName = "Checked positive UInt32 to exact binary64",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = uint32Payload,
        semantics = combinationalData,
        description =
          "one plain UInt32 evaluated continuously with no ready/valid " +
            "handshake, request acceptance, stall, or retained state; zero " +
            "is the sole rejected input and 1 through 0xffffffff is the exact domain"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = binary64Payload,
        semantics = combinationalData,
        description =
          "same-cycle exact IEEE-754 binary64 encoding without rounding only " +
            "when valid is high; for input zero the raw output is +1.0 while " +
            "valid is low, so the output must never be consumed"
      ),
      PortContract(
        name = "valid",
        direction = PortDirection.Output,
        payload = conversionValid,
        semantics = combinationalStatus,
        description =
          "same-cycle level high exactly when the UInt32 input is nonzero; " +
            "this is not a pulse, it provides no handshake or stall, and the " +
            "next input is evaluated immediately without a recovery sequence"
      )
    ),
    stateScope = StateScope.Stateless,
    stallBehavior = StallBehavior.FullyStallable,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(binary64ToUInt32Identity),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty
  )

  /**
    * Exact binary64-to-UInt32 conversion on positive integral values that fit
    * within UInt32.
    *
    * The RTL constructs an integer candidate and re-encodes it bit-for-bit.
    * This is a representation check; it performs no floating-point rounding,
    * arithmetic, NaN propagation, or infinity handling.
    */
  val binary64ToUInt32: ModuleContract = ModuleContract(
    identity = binary64ToUInt32Identity,
    displayName = "Checked positive integral binary64 to UInt32",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = binary64Payload,
        semantics = combinationalData,
        description =
          "one plain IEEE-754 binary64 stored-bit pattern evaluated continuously " +
            "with no ready/valid handshake, stall, or retained state; only exact " +
            "positive integers 1 through 0xffffffff belong to the accepted domain"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = uint32Payload,
        semantics = combinationalData,
        description =
          "same-cycle UInt32 candidate that is exact only when valid is high; " +
            "binary64 1.5 produces raw candidate 1 while valid is low, so an " +
            "invalid candidate must never be consumed or re-encoded"
      ),
      PortContract(
        name = "valid",
        direction = PortDirection.Output,
        payload = conversionValid,
        semantics = combinationalStatus,
        description =
          "same-cycle level high only for sign-zero integral binary64 values in " +
            "1 through 0xffffffff; zero, negative values, fractions, subnormals, " +
            "values at or above 2^32, infinities, and NaNs are rejected without " +
            "a pulse, stall, retained error, or recovery sequence"
      )
    ),
    stateScope = StateScope.Stateless,
    stallBehavior = StallBehavior.FullyStallable,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(uint32ToBinary64Identity),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty
  )
}
