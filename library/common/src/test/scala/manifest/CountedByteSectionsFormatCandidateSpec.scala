/*
 * ReMoZ | manifest | CountedByteSectionsFormatCandidateSpec
 *
 * - Publish an exact reciprocal sideband-count format profile.
 * - Reject a direct connection when the section capacity differs.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks the prospective public format boundary without changing the frozen catalog. */
class CountedByteSectionsFormatCandidateSpec extends AnyFlatSpec {
  behavior of "Counted byte-section format candidate"

  it should "publish an exact reciprocal sideband-count format profile" in {
    val concat = CountedByteSectionsContracts.concatenator(3, 1024, 12)
    val split = CountedByteSectionsContracts.splitter(3, 1024, 12)
    assert(concat.category == ModuleCategory.FormatEncapsulation)
    assert(split.category == ModuleCategory.FormatEncapsulation)
    assert(concat.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(split.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(concat.inverse.contains(split.identity))
    assert(split.inverse.contains(concat.identity))
    assert(CategoryContractPolicy.validate(concat).isEmpty)
    assert(CategoryContractPolicy.validate(split).isEmpty)
    val encoded = concat.outputs.find(_.name == "out").get.payload
    val decoded = split.inputs.find(_.name == "in").get.payload
    assert(encoded == decoded)
    assert(encoded == PayloadType.Bytes(1, Some(
      "modularhwcomp.format.counted-byte-sections-sideband-v1-s3-m1024-f12")))
    val complete = concat.outputs.find(_.name == "complete").get.payload
    assert(complete == PayloadType.Scalar(
      ScalarFormat.UInt(12), envelope = ScalarEnvelope.BareDecoupled))
  }

  it should "reject a direct connection when the section capacity differs" in {
    val concat = CountedByteSectionsContracts.concatenator(3, 1024)
    val split = CountedByteSectionsContracts.splitter(3, 512)
    val producer = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("concat", concat), concat)
    val consumer = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("split", split), split)
    val graph = ModuleInstanceGraph.build(
      ModuleIdentity.requireValid("modularhwcomp.test.counted-section-mismatch"),
      Vector(producer, consumer),
      Vector(ModuleInstanceEdge(producer.identity, "out", consumer.identity, "in")))
    assert(graph.isLeft)
    assert(graph.left.toOption.get.exists(_.code == "invalid-edge"))
  }

  it should "retain a fully native matching reciprocal graph" in {
    val graph = CountedByteSectionsInstanceGraphs.roundTrip(3, 1024)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.isFullyNative)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
  }
}
