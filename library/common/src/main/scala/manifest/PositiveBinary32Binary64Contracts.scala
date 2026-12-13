/*
 * ReMoZ | manifest | PositiveBinary32Binary64Contracts
 *
 * Describe the precision field in SZ3 metadata.
 * - Encode a positive binary32 bound exactly in a binary64 field.
 * - Restrict the inverse to exact conversions.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the exact positive binary32/binary64 representation
  * boundary used to serialize a binary32 SZ3 error bound in its binary64 field.
  */
object PositiveBinary32Binary64Contracts {
  val binary32ToBinary64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.positive-binary32-to-binary64-exact")
  val binary64ToBinary32Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.positive-binary64-to-binary32-exact")

  val binary32: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary32, envelope = ScalarEnvelope.BareCombinational)
  val binary64: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary64, envelope = ScalarEnvelope.BareCombinational)
  private val valid = PayloadType.Record(
    "modularhwcomp.record.numeric-conversion-valid")
  private val data = PortSemantics(
    PortRole.Data, TransferProtocol.Combinational,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Beat, OrderingSemantics.InOrder)

  private def contract(
      identity: ModuleIdentity,
      displayName: String,
      input: PayloadType,
      output: PayloadType,
      inverse: ModuleIdentity,
      inputDescription: String,
      outputDescription: String,
      validDescription: String
  ): ModuleContract = ModuleContract(
    identity = identity,
    displayName = displayName,
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.BeatTransform,
    ports = Vector(
      PortContract("in", PortDirection.Input, input, data, inputDescription),
      PortContract("out", PortDirection.Output, output, data,
        outputDescription),
      PortContract("valid", PortDirection.Output, valid, status,
        validDescription)
    ),
    stateScope = StateScope.Stateless,
    stallBehavior = StallBehavior.FullyStallable,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = Some(inverse),
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty
  )

  val binary32ToBinary64: ModuleContract = contract(
    binary32ToBinary64Identity,
    "Checked positive binary32 to exact binary64",
    binary32,
    binary64,
    binary64ToBinary32Identity,
    "one binary32 word evaluated continuously with no ready/valid handshake " +
      "or stall; only positive finite nonzero normals and subnormals are accepted",
    "same-cycle exact binary64 value without rounding only when valid is high; " +
      "invalid input returns canonical zero and must never be consumed",
    "same-cycle level, not a pulse, proving the restricted positive finite " +
      "nonzero domain; no retained state or recovery sequence"
  )

  val binary64ToBinary32: ModuleContract = contract(
    binary64ToBinary32Identity,
    "Checked exact positive binary64 to binary32",
    binary64,
    binary32,
    binary32ToBinary64Identity,
    "one binary64 word evaluated continuously with no ready/valid handshake " +
      "or stall; only exact positive nonzero binary32 values are accepted",
    "same-cycle exact binary32 stored word without rounding only when valid is " +
      "high; invalid input returns canonical zero and must never be consumed",
    "same-cycle level, not a pulse; rejects rounding, underflow, overflow, " +
      "zero, negative, infinity, and NaN cases with no recovery sequence"
  )
}
