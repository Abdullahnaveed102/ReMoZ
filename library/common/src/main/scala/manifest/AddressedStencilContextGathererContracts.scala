/*
 * ReMoZ | manifest | AddressedStencilContextGathererContracts
 *
 * Native contract for the reusable addressed stencil context gatherer.
 * - Methods: requestPayload, resultPayload, gatherer.
 */

package modularhwcomp.manifest

import chisel3.util.log2Ceil
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for the reusable addressed stencil context gatherer. */
object AddressedStencilContextGathererContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.scheduling.addressed-stencil-context-gatherer")

  private def width(count: Int): Int = math.max(1, log2Ceil(count))

  def requestPayload(
      scheduleLength: Int,
      addressSpaceSize: Int,
      levelCount: Int,
      maxOperands: Int,
      kernelTagBits: Int): PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      "modularhwcomp.record.stencil-context-gather-request",
      Vector(
        NumericRecordField("address", ScalarFormat.UInt(width(addressSpaceSize))),
        NumericRecordField("frame_end", ScalarFormat.UInt(1)),
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("frame_start", ScalarFormat.UInt(1)),
        NumericRecordField("include_destination", ScalarFormat.UInt(1)),
        NumericRecordField("kernel_tag", ScalarFormat.UInt(kernelTagBits)),
        NumericRecordField("level", ScalarFormat.UInt(width(levelCount))),
        NumericRecordField("operand_count",
          ScalarFormat.UInt(width(maxOperands + 1)))) ++
        (0 until maxOperands).map(index => NumericRecordField(
          s"operand_${index}_address",
          ScalarFormat.UInt(width(addressSpaceSize)))) ++
        Vector(NumericRecordField(
          "schedule_position", ScalarFormat.UInt(width(scheduleLength)))))

  def resultPayload(
      format: ScalarFormat,
      scheduleLength: Int,
      addressSpaceSize: Int,
      levelCount: Int,
      maxOperands: Int,
      kernelTagBits: Int): PayloadType.NumericRecord = {
    require(format.isNumeric,
      "stencil context result requires an explicitly numeric scalar format")
    PayloadType.NumericRecord(
      "modularhwcomp.record.stencil-context-gather-result",
      Vector(
        NumericRecordField("address", ScalarFormat.UInt(width(addressSpaceSize))),
        NumericRecordField("destination_bits", format),
        NumericRecordField("destination_valid", ScalarFormat.UInt(1)),
        NumericRecordField("frame_end", ScalarFormat.UInt(1)),
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("frame_start", ScalarFormat.UInt(1)),
        NumericRecordField("is_valid", ScalarFormat.UInt(1)),
        NumericRecordField("kernel_tag", ScalarFormat.UInt(kernelTagBits)),
        NumericRecordField("level", ScalarFormat.UInt(width(levelCount))),
        NumericRecordField("operand_count",
          ScalarFormat.UInt(width(maxOperands + 1)))) ++
        (0 until maxOperands).map(index => NumericRecordField(
          s"operand_${index}_bits", format)) ++
        Vector(
          NumericRecordField(
            "schedule_position", ScalarFormat.UInt(width(scheduleLength))),
          NumericRecordField("status", ScalarFormat.UInt(4))))
  }

  private val contextBeat = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Beat, OrderingSemantics.ExplicitAddress)
  private val readRequest = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
  private val readResponse = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.InOrder)

  def gatherer(
      format: ScalarFormat,
      scheduleLength: Int,
      addressSpaceSize: Int,
      levelCount: Int,
      maxOperands: Int,
      kernelTagBits: Int): ModuleContract = {
    require(format.isNumeric)
    require(scheduleLength >= 2)
    require(addressSpaceSize >= 2)
    require(levelCount >= 1)
    require(maxOperands >= 1)
    require(kernelTagBits >= 1)
    val addressFormat = ScalarFormat.UInt(width(addressSpaceSize))
    ModuleContract(
      identity = identity,
      displayName = "Addressed stencil context gatherer",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.StorageBuffering,
      interfaceProfile = InterfaceProfile.AddressedStore,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          requestPayload(scheduleLength, addressSpaceSize, levelCount,
            maxOperands, kernelTagBits),
          contextBeat,
          "one stallable visit with a nonempty ordered operand prefix; inactive " +
            "operand addresses must be zero and include_destination selects an " +
            "optional leading read of address"),
        PortContract(
          "read_request", PortDirection.Output,
          PayloadType.Scalar(
            addressFormat, envelope = ScalarEnvelope.BareDecoupled),
          readRequest,
          "at most one accepted addressed read is outstanding; destination, " +
            "when selected, precedes active operand addresses in lane order"),
        PortContract(
          "read_response", PortDirection.Input,
          PayloadType.Scalar(
            format, envelope = ScalarEnvelope.BareDecoupled),
          readResponse,
          "exactly one response for the outstanding request; response order " +
            "must match accepted requests because the physical port carries no tag"),
        PortContract(
          "out", PortDirection.Output,
          resultPayload(format, scheduleLength, addressSpaceSize, levelCount,
            maxOperands, kernelTagBits),
          contextBeat,
          "one durable visit context preserving metadata and stored patterns; " +
            "destination_valid states whether destination_bits was read, active " +
            "operand values retain address order, and inactive value lanes are zero")),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "address-space-size" -> addressSpaceSize.toString,
        "data-format" -> format.canonicalName,
        "kernel-tag-bits" -> kernelTagBits.toString,
        "level-count" -> levelCount.toString,
        "max-operands" -> maxOperands.toString,
        "schedule-length" -> scheduleLength.toString))
  }
}
