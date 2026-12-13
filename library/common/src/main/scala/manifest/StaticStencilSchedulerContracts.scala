/*
 * ReMoZ | manifest | StaticStencilSchedulerContracts
 *
 * Native contract for an elaboration-fixed addressed-stencil scheduler.
 * - Methods: schedulePayload, scheduler.
 */

package modularhwcomp.manifest

import chisel3.util.log2Ceil
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for an elaboration-fixed addressed-stencil scheduler. */
object StaticStencilSchedulerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.scheduling.static-stencil-scheduler")

  private def width(count: Int): Int = math.max(1, log2Ceil(count))

  val commandPayload: PayloadType.NumericRecord =
    StaticIndexLevelSchedulerContracts.commandPayload

  def schedulePayload(
      scheduleLength: Int,
      addressSpaceSize: Int,
      levelCount: Int,
      maxOperands: Int,
      kernelTagBits: Int): PayloadType.NumericRecord = {
    require(scheduleLength >= 2)
    require(addressSpaceSize >= 2)
    require(levelCount >= 1)
    require(maxOperands >= 1)
    require(kernelTagBits >= 1)
    PayloadType.NumericRecord(
      "modularhwcomp.record.static-stencil-schedule-beat",
      Vector(
        NumericRecordField("address",
          ScalarFormat.UInt(width(addressSpaceSize))),
        NumericRecordField("frame_end", ScalarFormat.UInt(1)),
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("frame_start", ScalarFormat.UInt(1)),
        NumericRecordField("kernel_tag", ScalarFormat.UInt(kernelTagBits)),
        NumericRecordField("level", ScalarFormat.UInt(width(levelCount))),
        NumericRecordField("operand_count",
          ScalarFormat.UInt(width(maxOperands + 1)))) ++
        (0 until maxOperands).map(index => NumericRecordField(
          s"operand_${index}_address",
          ScalarFormat.UInt(width(addressSpaceSize)))) ++
        Vector(NumericRecordField(
          "schedule_position", ScalarFormat.UInt(width(scheduleLength)))))
  }

  private val commandSemantics = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val scheduleSemantics = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.ExplicitAddress)

  def scheduler(
      scheduleLength: Int,
      addressSpaceSize: Int,
      levelCount: Int,
      maxOperands: Int,
      kernelTagBits: Int,
      scheduleBinding: String): ModuleContract = {
    require(scheduleBinding != null && scheduleBinding.nonEmpty)
    ModuleContract(
      identity = identity,
      displayName = "Static addressed-stencil scheduler",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "command", PortDirection.Input, commandPayload, commandSemantics,
          "one ready/valid frame command selecting canonical forward order or " +
            "its exact reversal; another command is accepted only after the " +
            "current traversal retires"),
        PortContract(
          "out", PortDirection.Output,
          schedulePayload(scheduleLength, addressSpaceSize, levelCount,
            maxOperands, kernelTagBits),
          scheduleSemantics,
          s"exactly $scheduleLength stall-stable addressed metadata beats; " +
            "every destination is unique, operand_count identifies the valid " +
            "ordered operand prefix, every inactive operand address is zero, " +
            "kernel_tag is caller-defined, schedule_position remains the " +
            "canonical forward position, and frame_id is preserved")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(scheduleLength),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "address-space-size" -> addressSpaceSize.toString,
        "kernel-tag-bits" -> kernelTagBits.toString,
        "level-count" -> levelCount.toString,
        "max-operands" -> maxOperands.toString,
        "schedule-binding" -> scheduleBinding,
        "schedule-length" -> scheduleLength.toString))
  }
}
