/*
 * ReMoZ | manifest | AddressedStencilContextGathererNativeContractsSpec
 *
 * - Match physical request and result widths.
 * - Publish a valid datatype-parameterized generic service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.blocking.{
  StencilContextGatherRequest,
  StencilContextGatherResult
}
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the reusable gatherer physical and semantic native boundary. */
class AddressedStencilContextGathererNativeContractsSpec
    extends AnyFlatSpec {
  private val contract = AddressedStencilContextGathererContracts.gatherer(
    ScalarFormat.binary32,
    scheduleLength = 255,
    addressSpaceSize = 256,
    levelCount = 5,
    maxOperands = 6,
    kernelTagBits = 4)

  behavior of "Addressed stencil context gatherer native contract"

  it should "match physical request and result widths" in {
    val request = new StencilContextGatherRequest(255, 256, 5, 6, 4)
    val result = new StencilContextGatherResult(255, 256, 5, 6, 4, 32)
    assert(request.schedulePosition.getWidth == 8)
    assert(request.address.getWidth == 8)
    assert(request.level.getWidth == 3)
    assert(request.kernelTag.getWidth == 4)
    assert(request.operandCount.getWidth == 3)
    assert(request.operandAddresses.length == 6)
    assert(result.destinationBits.getWidth == 32)
    assert(result.operandBits.length == 6)
    assert(result.operandBits.forall(_.getWidth == 32))
    assert(result.status.getWidth == 4)
  }

  it should "publish a valid datatype-parameterized generic service" in {
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.StorageBuffering)
    assert(contract.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.stallBehavior == StallBehavior.FullyStallable)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    assert(ModuleRegistry.build(Vector(RegistryEntry(contract))).isRight)
    val bindings = contract.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap
    assert(bindings("data-format") == "ieee-binary32")
    assert(bindings("max-operands") == "6")
  }

  it should "make the untagged single-outstanding memory protocol explicit" in {
    val requestPort = contract.ports.find(_.name == "read_request").get
    val responsePort = contract.ports.find(_.name == "read_response").get
    assert(requestPort.payload == PayloadType.Scalar(
      ScalarFormat.UInt(8), envelope = ScalarEnvelope.BareDecoupled))
    assert(responsePort.payload == PayloadType.Scalar(
      ScalarFormat.binary32, envelope = ScalarEnvelope.BareDecoupled))
    val text = contract.ports.map(_.description).mkString(" ").toLowerCase
    Vector("at most one", "no tag", "inactive value lanes are zero")
      .foreach(phrase => assert(text.contains(phrase), phrase + ": " + text))
  }
}
