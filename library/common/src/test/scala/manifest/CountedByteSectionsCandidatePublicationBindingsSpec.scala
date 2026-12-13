/*
 * ReMoZ | manifest | CountedByteSectionsCandidatePublicationBindingsSpec
 *
 * - Validate two exact generic format source types.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema.ModuleCategory
import org.scalatest.flatspec.AnyFlatSpec

/** Candidate-release accounting only; the frozen public catalog is unchanged. */
class CountedByteSectionsCandidatePublicationBindingsSpec extends AnyFlatSpec {
  behavior of "Counted byte-section candidate bindings"

  it should "validate two exact generic format source types" in {
    val registry = CountedByteSectionsCandidatePublicationBindings.registry
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(registry.size == 2)
    assert(registry.sourceTypes == Vector(
      "CountedByteSectionConcatenator", "CountedByteSectionSplitter"))
    assert(registry.bindings.forall(
      _.contract.category == ModuleCategory.FormatEncapsulation))
    assert(registry.bindings.forall(_.profileId == "three_sections_1024"))
  }
}
