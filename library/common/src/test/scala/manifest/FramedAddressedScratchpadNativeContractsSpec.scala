/*
 * ReMoZ | manifest | FramedAddressedScratchpadNativeContractsSpec
 *
 * - Match the physical write record.
 * - Publish a valid generic exact addressed-store service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import modularhwcomp.storage.AddressedScratchpadWrite
import org.scalatest.flatspec.AnyFlatSpec

class FramedAddressedScratchpadNativeContractsSpec extends AnyFlatSpec {
  behavior of "framed addressed scratchpad native contract"

  it should "match the physical write record" in {
    val write = new AddressedScratchpadWrite(capacity = 256, dataWidth = 32)
    assert(write.elements.keySet == Set("address", "data"))
    assert(write.address.getWidth == 8)
    assert(write.data.getWidth == 32)
    val payload = FramedAddressedScratchpadContracts
      .writePayload(ScalarFormat.binary32, 256)
    assert(payload.fields.map(_.format) ==
      Vector(ScalarFormat.UInt(8), ScalarFormat.binary32))
  }

  it should "publish a valid generic exact addressed-store service" in {
    val contract = FramedAddressedScratchpadContracts
      .scratchpad(ScalarFormat.binary32, 256)
    assert(contract.ports.map(_.name) == Vector(
      "cfg", "load", "read_request", "read_response", "write",
      "release", "error", "active"))
    assert(contract.category == ModuleCategory.StorageBuffering)
    assert(contract.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
  }
}
