/*
 * ReMoZ | manifest | StaticStencilSchedulerNativeContractsSpec
 *
 * - Publish one strict reusable scheduling boundary.
 * - Publish explicit dimensions tags and operand-prefix semantics.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the contributor-visible addressed-stencil scheduler contract. */
class StaticStencilSchedulerNativeContractsSpec extends AnyFlatSpec {
  private def contract = StaticStencilSchedulerContracts.scheduler(
    scheduleLength = 255,
    addressSpaceSize = 256,
    levelCount = 5,
    maxOperands = 6,
    kernelTagBits = 4,
    scheduleBinding = "hpez-2.0-q2-fp32-16x16")

  behavior of "StaticStencilScheduler native contract"

  it should "publish one strict reusable scheduling boundary" in {
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.ProtocolController)
    assert(contract.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(255))
    assert(contract.ports.map(_.name) == Vector("command", "out"))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    assert(ModuleRegistry.build(Vector(RegistryEntry(contract))).isRight)
  }

  it should "publish explicit dimensions tags and operand-prefix semantics" in {
    val bindings = contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap
    assert(bindings("schedule-length") == "255")
    assert(bindings("address-space-size") == "256")
    assert(bindings("max-operands") == "6")
    assert(bindings("kernel-tag-bits") == "4")
    assert(contract.ports.last.description.contains("inactive operand"))
    assert(contract.ports.last.semantics.ordering ==
      OrderingSemantics.ExplicitAddress)
  }
}
