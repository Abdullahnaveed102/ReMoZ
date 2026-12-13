/*
 * ReMoZ | manifest | HpezFp32Traversal16x16NativeContractsSpec
 *
 * - Match the physical typed visit boundary.
 * - Publish one exact family core bound to the official trace.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.families.hpez.HpezFp32TraversalVisit16x16
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks HPEZ’s family binding to the reusable stencil scheduler. */
class HpezFp32Traversal16x16NativeContractsSpec extends AnyFlatSpec {
  behavior of "HPEZ Q2 FP32 16x16 traversal native contract"

  it should "match the physical typed visit boundary" in {
    val visit = new HpezFp32TraversalVisit16x16
    assert(visit.elements.keySet == Set(
      "frameId", "schedulePosition", "address", "level", "kind",
      "operandCount", "operandAddresses", "frameStart", "frameEnd"))
    assert(visit.address.getWidth == 8)
    assert(visit.schedulePosition.getWidth == 8)
    assert(visit.level.getWidth == 3)
    assert(visit.kind.getWidth == 4)
    assert(visit.operandCount.getWidth == 3)
    assert(visit.operandAddresses.length == 6)
    val fields = HpezFp32Traversal16x16Contracts.visitPayload.fields
    assert(fields.exists(field =>
      field.name == "kind" && field.format == ScalarFormat.UInt(4)))
    assert(!fields.exists(_.name == "kernel_tag"))
  }

  it should "publish one exact family core bound to the official trace" in {
    val contract = HpezFp32Traversal16x16Contracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.ProtocolController)
    assert(contract.reuseScope == ReuseScope.FamilyCore("hpez"))
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(255))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    assert(ModuleRegistry.build(Vector(RegistryEntry(contract))).isRight)
  }

  it should "bind the family meaning to the generic scheduler" in {
    val bindings = HpezFp32Traversal16x16Contracts.service
      .elaborationParameters.map(binding => binding.name -> binding.value).toMap
    assert(bindings("generic-scheduler") ==
      StaticStencilSchedulerContracts.identity.value)
    assert(bindings("oracle-profile") ==
      "hpez-fp32-2d-16x16-q2-abs")
    assert(bindings("reference-version") == "qoz-2.0.0.0")
  }
}
