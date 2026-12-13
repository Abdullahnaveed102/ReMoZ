/*
 * ReMoZ | manifest | StaticIndexLevelSchedulerContracts
 *
 * Native contract for an elaboration-fixed hierarchical address scheduler.
 * - Methods: schedulePayload, scheduler.
 */

package modularhwcomp.manifest

import chisel3.util.log2Ceil
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native contract for an elaboration-fixed hierarchical address scheduler. */
object StaticIndexLevelSchedulerContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.scheduling.static-index-level-scheduler")

  val commandPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.index-level-schedule-command",
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("reverse", ScalarFormat.UInt(1))))

  private def width(count: Int): Int = math.max(1, log2Ceil(count))

  def schedulePayload(
      itemCount: Int,
      levelCount: Int): PayloadType.NumericRecord = {
    require(itemCount >= 2, "hierarchy schedule needs at least two items")
    require(levelCount >= 1, "hierarchy schedule needs at least one level")
    PayloadType.NumericRecord(
      "modularhwcomp.record.index-level-schedule-beat",
      Vector(
        NumericRecordField("address", ScalarFormat.UInt(width(itemCount))),
        NumericRecordField("frame_end", ScalarFormat.UInt(1)),
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField("frame_start", ScalarFormat.UInt(1)),
        NumericRecordField("level", ScalarFormat.UInt(width(levelCount))),
        NumericRecordField(
          "schedule_position", ScalarFormat.UInt(width(itemCount)))))
  }

  private val commandSemantics = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder)
  private val scheduleSemantics = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.ExplicitAddress)

  def scheduler(
      itemCount: Int,
      levelCount: Int,
      scheduleBinding: String): ModuleContract = {
    require(scheduleBinding != null && scheduleBinding.nonEmpty,
      "schedule binding must be explicit")
    ModuleContract(
      identity = identity,
      displayName = "Static hierarchical index and level scheduler",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "command",
          PortDirection.Input,
          commandPayload,
          commandSemantics,
          "one ready/valid frame command; reverse zero selects canonical " +
            "forward order and reverse one selects its exact reversal; no " +
            "second command is accepted until the current schedule retires"),
        PortContract(
          "out",
          PortDirection.Output,
          schedulePayload(itemCount, levelCount),
          scheduleSemantics,
          s"exactly $itemCount stall-stable metadata beats per command; " +
            "address is a complete permutation of the external item range, " +
            "level is the elaboration-bound owning level, schedule_position " +
            "always names canonical forward position, frame markers describe " +
            "transfer order, and frame_id is preserved")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(itemCount),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "item-count" -> itemCount.toString,
        "level-count" -> levelCount.toString,
        "schedule-binding" -> scheduleBinding))
  }
}
