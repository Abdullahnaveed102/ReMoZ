/*
 * ReMoZ | manifest | CountedByteSectionsNativeContractsSpec
 *
 * - Publish a reciprocal strict generic format pair.
 * - Form one direct native round-trip edge.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class CountedByteSectionsNativeContractsSpec extends AnyFlatSpec {
  behavior of "Counted byte-section native contracts"

  it should "publish a reciprocal strict generic format pair" in {
    val concat = CountedByteSectionsContracts.concatenator(3, 1024)
    val split = CountedByteSectionsContracts.splitter(3, 1024)
    assert(concat.inverse.contains(split.identity))
    assert(split.inverse.contains(concat.identity))
    assert(concat.reuseScope == ReuseScope.GenericPrimitive)
    assert(split.reuseScope == ReuseScope.GenericPrimitive)
    assert(concat.inputs.map(_.name) == Vector(
      "cfg", "section_0", "section_1", "section_2"))
    assert(split.outputs.map(_.name) == Vector(
      "section_0", "section_1", "section_2", "complete", "error", "busy"))
    assert(CategoryContractPolicy.validate(concat).isEmpty,
      CategoryContractPolicy.validate(concat).mkString("; "))
    assert(CategoryContractPolicy.validate(split).isEmpty,
      CategoryContractPolicy.validate(split).mkString("; "))
  }

  it should "form one direct native round-trip edge" in {
    val graph = CountedByteSectionsInstanceGraphs.roundTrip(3, 1024)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }
}
