/*
 * ReMoZ | manifest | MgardFp32TransformNativeContractsSpec
 *
 * Check the forward and inverse MGARD transform contracts.
 * - Verify that both directions use the same frame type.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import org.scalatest.flatspec.AnyFlatSpec

/** Locks reciprocal full-hierarchy MGARD transform boundaries. */
class MgardFp32TransformNativeContractsSpec extends AnyFlatSpec {
  behavior of "complete MGARD FP32 transform contracts"

  it should "be exact reciprocal family profiles over the same frame type" in {
    val forward = MgardFp32TransformContracts.forward
    val inverse = MgardFp32TransformContracts.inverse
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(forward.reuseScope == inverse.reuseScope)
    assert(forward.ports.find(_.name == "in").map(_.payload) ==
      inverse.ports.find(_.name == "out").map(_.payload))
    assert(CategoryContractPolicy.validate(forward).isEmpty,
      CategoryContractPolicy.validate(forward).mkString("; "))
    assert(CategoryContractPolicy.validate(inverse).isEmpty,
      CategoryContractPolicy.validate(inverse).mkString("; "))
  }
}
