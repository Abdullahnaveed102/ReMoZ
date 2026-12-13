/*
 * ReMoZ | manifest | FramedStaticPermutationNativeContractsSpec
 *
 * - Publish a datatype-neutral exact reciprocal scheduling primitive.
 * - Bind exact reciprocal binary32 schedules for MGARD.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Strict generic and MGARD-bound framed-permutation contract checks. */
class FramedStaticPermutationNativeContractsSpec extends AnyFlatSpec {
  behavior of "framed static permutation contracts"

  it should "publish a datatype-neutral exact reciprocal scheduling primitive" in {
    val generic = FramedStaticPermutationContracts.permutation(
      ScalarFormat.SInt(16), 8, "example-eight-position-permutation")
    assert(generic.category == ModuleCategory.StorageBuffering)
    assert(generic.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(generic.correctness == modularhwcomp.manifest.CorrectnessClass.Exact)
    assert(generic.reuseScope ==
      modularhwcomp.manifest.ReuseScope.GenericPrimitive)
    assert(generic.inverse.contains(
      FramedStaticPermutationContracts.identity))
    assert(generic.numericOperationPolicy.isEmpty)
    assert(CategoryContractPolicy.validate(generic).isEmpty,
      CategoryContractPolicy.validate(generic).mkString("; "))
  }

  it should "bind exact reciprocal binary32 schedules for MGARD" in {
    val forward = FramedStaticPermutationContracts.mgardShuffle64
    val inverse = FramedStaticPermutationContracts.mgardUnshuffle64
    assert(forward.ports.head.payload == inverse.ports.head.payload)
    assert(forward.ports(1).payload == inverse.ports(1).payload)
    assert(forward.elaborationParameters != inverse.elaborationParameters)
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
  }
}
