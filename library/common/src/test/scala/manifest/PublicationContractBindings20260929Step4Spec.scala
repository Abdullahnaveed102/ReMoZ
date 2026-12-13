/*
 * ReMoZ | manifest | PublicationContractBindings20260929Step4Spec
 *
 * - Retain every predecessor binding and add only two divider profiles.
 * - Change schedule only while preserving the exact public semantics.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks the additive scalar/radix-8 parameter profiles used by Step 4. */
class PublicationContractBindings20260929Step4Spec extends AnyFlatSpec {
  behavior of "the Step-4 publication binding successor"

  it should "retain every predecessor binding and add only two divider profiles" in {
    val predecessor = PublicationContractBindings20260923.bindings
    val successor = PublicationContractBindings20260929Step4.bindings
    assert(successor.take(predecessor.size) == predecessor)
    assert(successor.size == 257)
    assert(successor.map(_.sourceType).distinct.size == 149)
    assert(PublicationContractBindings20260929Step4.registry.isRight)

    val additions =
      PublicationContractBindings20260929Step4.implementationAlternativeBindings
    assert(additions.map(_.profileId).toSet == Set(
      "uint33_uint32_q1", "uint33_uint32_q3"))
    assert(additions.forall(
      _.sourceType == "IterativeAsymmetricUnsignedDivider"))
  }

  it should "change schedule only while preserving the exact public semantics" in {
    val byProfile =
      PublicationContractBindings20260929Step4.implementationAlternativeBindings
        .map(row => row.profileId -> row).toMap
    val scalar = byProfile("uint33_uint32_q1")
    val radix8 = byProfile("uint33_uint32_q3")

    assert(scalar.parameterSet.bindings.toSet == Set(
      "dividend-bits" -> "33",
      "divisor-bits" -> "32",
      "quotient-bits-per-cycle" -> "1"))
    assert(radix8.parameterSet.bindings.toSet == Set(
      "dividend-bits" -> "33",
      "divisor-bits" -> "32",
      "quotient-bits-per-cycle" -> "3"))

    val left = scalar.contract
    val right = radix8.contract
    assert(left.identity == right.identity)
    assert(left.category == right.category)
    assert(left.interfaceProfile == right.interfaceProfile)
    assert(left.ports == right.ports)
    assert(left.stateScope == right.stateScope)
    assert(left.stallBehavior == right.stallBehavior)
    assert(left.correctness == right.correctness)
    assert(left.maxOutputPerInput == right.maxOutputPerInput)
    assert(left.inverse == right.inverse)
    assert(left.reuseScope == right.reuseScope)
  }

  it should "emit a deterministic unique nine-column registry" in {
    val lines = PublicationContractBindings20260929Step4.tsv.linesIterator.toVector
    assert(lines.size == 258)
    assert(lines.head.split("\\t", -1).length == 9)
    assert(lines.tail.forall(_.split("\\t", -1).length == 9))
    assert(lines.tail.distinct.size == 257)
    assert(lines.exists(_.startsWith(
      "IterativeAsymmetricUnsignedDivider\tuint33_uint32_q1\t")))
    assert(lines.exists(_.startsWith(
      "IterativeAsymmetricUnsignedDivider\tuint33_uint32_q3\t")))
  }
}
