/*
 * ReMoZ | manifest | StaticIndexLevelSchedulerNativeContractsSpec
 *
 * - Publish one strict reusable scheduling boundary.
 * - Make schedule extent level count and binding explicit.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the contributor-visible scheduler boundary independently of MGARD. */
class StaticIndexLevelSchedulerNativeContractsSpec extends AnyFlatSpec {
  behavior of "StaticIndexLevelScheduler native contract"

  it should "publish one strict reusable scheduling boundary" in {
    val contract = StaticIndexLevelSchedulerContracts.scheduler(
      itemCount = 64,
      levelCount = 7,
      scheduleBinding = "mgard-1d-64-v1")
    assert(contract.identity == ModuleIdentity.requireValid(
      "modularhwcomp.generic.scheduling.static-index-level-scheduler"))
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.ProtocolController)
    assert(contract.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(64))
    assert(contract.ports.map(_.name) == Vector("command", "out"))
    assert(contract.inverse.isEmpty)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    assert(ModuleRegistry.build(Vector(RegistryEntry(contract))).isRight)
  }

  it should "make schedule extent level count and binding explicit" in {
    val contract = StaticIndexLevelSchedulerContracts.scheduler(
      itemCount = 64,
      levelCount = 7,
      scheduleBinding = "mgard-1d-64-v1")
    assert(contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap == Map(
        "item-count" -> "64",
        "level-count" -> "7",
        "schedule-binding" -> "mgard-1d-64-v1"))
    assert(contract.ports.last.semantics.ordering ==
      OrderingSemantics.ExplicitAddress)
    assert(contract.ports.last.description.contains("complete permutation"))
  }
}
