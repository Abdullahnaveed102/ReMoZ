/*
 * ReMoZ | manifest | PublicationContractBindings20261001R17Spec
 *
 * - Leave both dated predecessors unchanged as the live catalog grows.
 * - Emit a deterministic unique nine-column table.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema.ModuleCategory
import org.scalatest.flatspec.AnyFlatSpec

/** Locks R17 as an exact one-row successor of the immutable Step-4 release. */
class PublicationContractBindings20261001R17Spec extends AnyFlatSpec {
  behavior of "the R17 publication binding successor"

  it should "preserve every Step-4 row and add only the prefetched store" in {
    val predecessor = PublicationContractBindings20260929Step4.bindings
    val successor = PublicationContractBindings20261001R17.bindings

    assert(predecessor.size == 257)
    assert(predecessor.map(_.sourceType).distinct.size == 149)
    assert(successor.take(predecessor.size) == predecessor)
    assert(successor.size == 258)
    assert(successor.map(_.sourceType).distinct.size == 150)
    assert(PublicationContractBindings20261001R17.registry.isRight)

    val additions = PublicationContractBindings20261001R17.sharedReaderBindings
    assert(additions.size == 1)
    assert(additions.head.sourceType == "PrefetchedAddressedByteStore")
    assert(additions.head.profileId == "opaque_byte8")
    assert(additions.head.usage == "connected-codec-internal")
    assert(additions.head.contract.category == ModuleCategory.StorageBuffering)
  }

  it should "leave both dated predecessors unchanged as the live catalog grows" in {
    assert(PublicationContractBindings20260923.bindings.size == 255)
    assert(PublicationContractBindings20260923.bindings
      .map(_.sourceType).distinct.size == 149)
    assert(PublicationContractBindings20260929Step4.bindings.size == 257)
    assert(PublicationContractBindings20260929Step4.bindings
      .map(_.sourceType).distinct.size == 149)
    assert(PublicationContractBindings.bindings.size == 254)
    assert(PublicationContractBindings.bindings.map(_.sourceType).distinct.size == 148)
  }

  it should "emit a deterministic unique nine-column table" in {
    val first = PublicationContractBindings20261001R17.tsv
    val second = PublicationContractBindings20261001R17.tsv
    assert(first == second)
    val lines = first.linesIterator.toVector
    assert(lines.size == 259)
    assert(lines.forall(_.split("\\t", -1).length == 9))
    assert(lines.tail.distinct.size == 258)
    assert(lines.count(_.startsWith(
      "PrefetchedAddressedByteStore\topaque_byte8\t")) == 1)
  }
}
