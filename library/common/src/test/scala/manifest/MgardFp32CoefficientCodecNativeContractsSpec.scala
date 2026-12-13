/*
 * ReMoZ | manifest | MgardFp32CoefficientCodecNativeContractsSpec
 *
 * - Publish family wrappers over compatible reusable frame types.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Native reciprocal, reuse-boundary, and numeric-policy checks. */
class MgardFp32CoefficientCodecNativeContractsSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 coefficient codec contracts"

  it should "publish family wrappers over compatible reusable frame types" in {
    val forward = MgardFp32CoefficientCodecContracts.quantizer
    val inverse = MgardFp32CoefficientCodecContracts.dequantizer
    Vector(forward, inverse).foreach { contract =>
      assert(contract.category == ModuleCategory.QuantizationTransform)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.reuseScope ==
        modularhwcomp.manifest.ReuseScope.FamilyCore("mgard"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(forward.ports(1).payload ==
      FramedBinary32LinearQuantizationContracts.quantizer(64).ports(1).payload)
    assert(forward.ports(2).payload ==
      FramedBinary32LinearQuantizationContracts.quantizer(64).ports(2).payload)
    assert(inverse.ports(1).payload == forward.ports(2).payload)
    assert(inverse.ports(2).payload == forward.ports(1).payload)
  }
}
