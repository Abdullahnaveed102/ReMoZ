/*
 * ReMoZ | manifest | RawBlockBinary32NumericViewContracts
 *
 * Native contract for explicit addressed raw-bits to binary32 interpretation.
 * - Methods: numericResponse, adapter.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for explicit addressed raw-bits to binary32 interpretation. */
object RawBlockBinary32NumericViewContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.raw-block-binary32-numeric-view"
  )

  private def addressBits(maxBlockSize: Int): Int = {
    require(maxBlockSize >= 1 && maxBlockSize <= 4096,
      "binary32 raw numeric-view capacity must be in [1, 4096]")
    math.max(1,
      Integer.SIZE - Integer.numberOfLeadingZeros(maxBlockSize - 1))
  }

  def numericResponse(
      maxBlockSize: Int
  ): PayloadType.NumericRecord = PayloadType.NumericRecord(
    s"modularhwcomp.record.raw-block-binary32-numeric-response-$maxBlockSize",
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("block_index", ScalarFormat.UInt(32)),
      NumericRecordField("item_count", ScalarFormat.UInt(32)),
      NumericRecordField("last_block", ScalarFormat.UInt(1)),
      NumericRecordField("position", ScalarFormat.UInt(addressBits(maxBlockSize))),
      NumericRecordField("stored_bits", ScalarFormat.binary32)
    )
  )

  private val addressedData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Addressed,
    ordering = OrderingSemantics.InOrder
  )

  def adapter(maxBlockSize: Int): ModuleContract = {
    addressBits(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Addressed raw-block binary32 numeric-view adapter",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          RawBlockArtifactStoreContracts.readResponse(
            ScalarFormat.binary32, maxBlockSize),
          addressedData,
          "one exact addressed stored-pattern response from the generic raw owner"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          numericResponse(maxBlockSize),
          addressedData,
          "the identical full tag, position, and 32 stored bits with binary32 " +
            "numeric semantics made explicit; no arithmetic, bit change, " +
            "canonicalization, buffering, or hidden exception policy"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-block-size" -> maxBlockSize.toString,
        "source-format" -> ScalarFormat.binary32.canonicalName
      ),
      numericOperationPolicy = None
    )
  }
}
