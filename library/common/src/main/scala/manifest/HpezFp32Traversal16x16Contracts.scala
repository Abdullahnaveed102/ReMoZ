/*
 * ReMoZ | manifest | HpezFp32Traversal16x16Contracts
 * Native family contract for the official HPEZ Q2 16x16 visit schedule.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native family contract for the official HPEZ Q2 16x16 visit schedule. */
object HpezFp32Traversal16x16Contracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.hpez.fp32-q2-traversal-16x16")

  val visitPayload: PayloadType.NumericRecord = PayloadType.NumericRecord(
    "modularhwcomp.record.hpez-fp32-traversal-visit-16x16",
    Vector(
      NumericRecordField("address", ScalarFormat.UInt(8)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1)),
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("kind", ScalarFormat.UInt(4)),
      NumericRecordField("level", ScalarFormat.UInt(3)),
      NumericRecordField("operand_count", ScalarFormat.UInt(3))) ++
      (0 until 6).map(index => NumericRecordField(
        s"operand_${index}_address", ScalarFormat.UInt(8))) ++
      Vector(NumericRecordField(
        "schedule_position", ScalarFormat.UInt(8))))

  val service: ModuleContract = {
    val generic = StaticStencilSchedulerContracts.scheduler(
      scheduleLength = 255,
      addressSpaceSize = 256,
      levelCount = 5,
      maxOperands = 6,
      kernelTagBits = 4,
      scheduleBinding = "hpez-2.0-q2-fp32-16x16")
    ModuleContract(
      identity = identity,
      displayName = "HPEZ Q2 FP32 16x16 interpolation traversal",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = generic.ports.map {
        case port if port.name == "out" =>
          port.copy(
            payload = visitPayload,
            description =
              "exactly 255 stall-stable HPEZ visits; kind replaces the " +
                "generic kernel_tag with the typed interpolation selection")
        case port => port
      },
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(255),
      inverse = None,
      reuseScope = ReuseScope.FamilyCore("hpez"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "generic-scheduler" -> StaticStencilSchedulerContracts.identity.value,
        "oracle-profile" -> "hpez-fp32-2d-16x16-q2-abs",
        "reference-version" -> "qoz-2.0.0.0",
        "schedule-sha256" ->
          "official-trace-level-address-order-255-nonanchor-visits"))
  }
}
