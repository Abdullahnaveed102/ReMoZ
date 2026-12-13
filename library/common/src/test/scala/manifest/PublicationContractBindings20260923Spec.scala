/*
 * ReMoZ | manifest | PublicationContractBindings20260923Spec
 *
 * - Preserve all frozen rows and add exactly two format profiles.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema.ModuleCategory
import org.scalatest.flatspec.AnyFlatSpec

/** Ensures the dated format addition cannot silently alter frozen bindings. */
class PublicationContractBindings20260923Spec extends AnyFlatSpec {
  behavior of "September 23 additive publication bindings"

  it should "preserve all frozen rows and add exactly two format profiles" in {
    val frozen = modularhwcomp.manifest.registry.PublicationContractRegistry
      .build(PublicationContractBindings.preR17Bindings)
      .fold(issues => fail(issues.mkString("; ")), identity)
    val expanded = PublicationContractBindings20260923.registry
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(frozen.size == 253)
    assert(frozen.sourceTypes.size == 147)
    assert(expanded.size == 255)
    assert(expanded.sourceTypes.size == 149)
    assert(frozen.bindings.map(_.key).toSet.subsetOf(
      expanded.bindings.map(_.key).toSet))
    val added = expanded.bindings.filterNot(row =>
      frozen.bindings.exists(_.key == row.key))
    assert(added.map(_.sourceType).toSet == Set(
      "CountedByteSectionConcatenator", "CountedByteSectionSplitter"))
    assert(added.forall(
      _.contract.category == ModuleCategory.FormatEncapsulation))
    assert(PublicationContractBindings20260923.tsv.linesIterator.size == 256)
  }
}
