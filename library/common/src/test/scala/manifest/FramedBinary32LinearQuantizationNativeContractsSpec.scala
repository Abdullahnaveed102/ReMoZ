/*
 * ReMoZ | manifest | FramedBinary32LinearQuantizationNativeContractsSpec
 *
 * - Publish a valid reciprocal generic frame pair.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Strict reciprocal and numeric-policy checks for framed linear coding. */
class FramedBinary32LinearQuantizationNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "framed binary32 linear quantization contracts"

  it should "publish a valid reciprocal generic frame pair" in {
    val forward = FramedBinary32LinearQuantizationContracts.quantizer(64)
    val inverse = FramedBinary32LinearQuantizationContracts.dequantizer(64)
    Vector(forward, inverse).foreach { contract =>
      assert(contract.category == ModuleCategory.QuantizationTransform)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.reuseScope ==
        modularhwcomp.manifest.ReuseScope.GenericPrimitive)
      assert(contract.numericOperationPolicy.nonEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(forward.ports(1).payload == inverse.ports(2).payload)
    assert(forward.ports(2).payload == inverse.ports(1).payload)
  }
}
