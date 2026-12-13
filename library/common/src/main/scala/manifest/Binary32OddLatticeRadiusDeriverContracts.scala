/*
 * ReMoZ | manifest | Binary32OddLatticeRadiusDeriverContracts
 *
 * Native schema-1.6 contract for the checked binary32 odd-lattice parameter service.
 * - Method: deriver.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.Binary32DyadicConstants

/**
  * Native schema-1.6 contract for the checked binary32 odd-lattice parameter
  * service.
  *
  * This primitive consumes already separated E and block-scale metadata and
  * derives one bounded integer radius/step pair.  It neither consumes samples
  * nor proves that a quantizer, reconstruction path, block, or codec satisfies
  * an application error requirement.
  */
object Binary32OddLatticeRadiusDeriverContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.arithmetic.binary32-odd-lattice-radius-deriver"
  )

  val requestSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-radius-request"
  val resultSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-radius-result"

  val requestPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    requestSchema,
    Vector(
      NumericRecordField(
        "coefficient",
        ScalarFormat.SInt(Binary32DyadicConstants.CoefficientBits)
      ),
      NumericRecordField(
        "binary_exponent",
        ScalarFormat.SInt(Binary32DyadicConstants.ExponentBits)
      ),
      NumericRecordField(
        "block_scale",
        ScalarFormat.SInt(Binary32DyadicConstants.ExponentBits)
      )
    )
  )

  val resultPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    resultSchema,
    Vector(
      NumericRecordField("metadata_valid", ScalarFormat.UInt(1)),
      NumericRecordField("capacity_available", ScalarFormat.UInt(1)),
      NumericRecordField("radius", ScalarFormat.UInt(63)),
      NumericRecordField("step", ScalarFormat.UInt(64))
    )
  )

  private val metadataBeat = PortSemantics(
    role = PortRole.Metadata,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Beat,
    ordering = OrderingSemantics.InOrder
  )

  /** Parameterless factory for the physically implemented metadata service. */
  def deriver: ModuleContract = ModuleContract(
    identity = identity,
    displayName = "Checked binary32 odd-lattice radius derivation service",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.ProtocolController,
    interfaceProfile = InterfaceProfile.ProtocolControl,
    ports = Vector(
      PortContract(
        name = "in",
        direction = PortDirection.Input,
        payload = requestPayload,
        semantics = metadataBeat,
        description =
          "one atomic metadata request representing positive E equal to " +
            "coefficient times two raised to binary_exponent and a lattice " +
            "quantum equal to two raised to block_scale; canonical metadata " +
            "requires coefficient in [1,0xffffff] and odd, binary_exponent and " +
            "block_scale each in [-149,127], and binary_exponent plus the " +
            "coefficient highest-set-bit index at most 127; an empty one-entry " +
            "reservation accepts immediately, while a full reservation accepts " +
            "only when its prior result retires in the same cycle"
      ),
      PortContract(
        name = "out",
        direction = PortDirection.Output,
        payload = resultPayload,
        semantics = metadataBeat,
        description =
          "one registered stable backpressured metadata result for every " +
            "accepted request; for valid metadata and available UInt63 " +
            "capacity, radius equals floor(E divided by two raised to " +
            "block_scale) exactly and step equals two times radius plus one, " +
            "so step is a nonzero odd UInt64; with d equal to binary_exponent " +
            "minus block_scale, d>=0 requires d<63 and coefficient <= " +
            "((2^63-1)>>d), while d<0 right-shifts coefficient and every shift " +
            "of 24 or more produces radius zero and step one; malformed " +
            "metadata produces metadata_valid=false, capacity_available=false, " +
            "radius=0, and step=0; a well-formed request whose exact radius " +
            "does not fit produces metadata_valid=true, " +
            "capacity_available=false, radius=0, and step=0; the one-entry " +
            "result remains stable under arbitrary backpressure and may retire " +
            "while a replacement request is accepted in the same cycle; this " +
            "metadata derivation introduces no default E and is not a sample " +
            "quantizer, reconstruction stage, compressor, decompressor, " +
            "whole-block proof, codec error-bound guarantee, or raw-fallback " +
            "decision"
      )
    ),
    stateScope = StateScope.Beat,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.GenericPrimitive,
    elaborationParameters = Vector.empty,
    // The available global policies describe value preservation, application
    // error guarantees, or predicate-only results.  None expresses a metadata
    // validity check followed by floor derivation and an independent capacity
    // outcome, so the typed records and formulas above remain authoritative.
    numericOperationPolicy = None
  )
}
