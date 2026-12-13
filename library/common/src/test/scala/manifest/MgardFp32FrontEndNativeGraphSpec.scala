/*
 * ReMoZ | manifest | MgardFp32FrontEndNativeGraphSpec
 *
 * - Publish reciprocal bounded family contracts.
 * - Connect three native modules in each direction.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import org.scalatest.flatspec.AnyFlatSpec

/** Contract and fully native graph closure for both MGARD front-end paths. */
class MgardFp32FrontEndNativeGraphSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 front-end native graphs"

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]) =
    result.fold(
      issues => fail(issues.map(item =>
        item.code + ": " + item.message).mkString("; ")),
      identity)

  it should "publish reciprocal bounded family contracts" in {
    val forward = MgardFp32FrontEndCodecContracts.compressor
    val inverse = MgardFp32FrontEndCodecContracts.decompressor
    Vector(forward, inverse).foreach { contract =>
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
  }

  it should "connect three native modules in each direction" in {
    val forward = requireGraph(MgardFp32FrontEndInstanceGraphs.compressor)
    val inverse = requireGraph(MgardFp32FrontEndInstanceGraphs.decompressor)
    assert(forward.isFullyNative && inverse.isFullyNative)
    assert(forward.nodeCount == 3 && forward.edgeCount == 2)
    assert(inverse.nodeCount == 3 && inverse.edgeCount == 2)
    assert(forward.edges.map(edge =>
      edge.producer.instanceKey + "->" + edge.consumer.instanceKey) ==
      Vector("shuffle->decompose", "decompose->quantize"))
    assert(inverse.edges.map(edge =>
      edge.producer.instanceKey + "->" + edge.consumer.instanceKey) ==
      Vector("dequantize->recompose", "recompose->unshuffle"))
  }
}
