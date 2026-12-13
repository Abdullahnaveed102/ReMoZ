/*
 * ReMoZ | manifest | SzpFp32CodecContractsSpec
 *
 * - Publish reciprocal schema-valid format boundaries.
 * - Form one fully native exact-upstream-format edge.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema.SchemaRevision
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the selected upstream SZp FP32 pair to one exact native byte edge. */
class SzpFp32CodecContractsSpec extends AnyFlatSpec {
  behavior of "complete selected upstream SZp binary32 contracts"

  it should "publish reciprocal schema-valid format boundaries" in {
    val forward = SzpFp32CodecContracts.compressor()
    val inverse = SzpFp32CodecContracts.decompressor()
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(CategoryContractPolicy.validate(forward).isEmpty,
      CategoryContractPolicy.validate(forward).mkString("; "))
    assert(CategoryContractPolicy.validate(inverse).isEmpty,
      CategoryContractPolicy.validate(inverse).mkString("; "))
    assert(inverse.contractRevision == SchemaRevision(1, 1))
    val output = inverse.ports.find(_.name == "out").get.description
    val result = inverse.ports.find(_.name == "result").get.description
    assert(output.contains("commit only on Success"))
    assert(result.contains("stalled sample retires before abort publication"))
    assert(result.contains("no output follows abort"))
    assert(result.contains("without external reset"))
  }

  it should "form one fully native exact-upstream-format edge" in {
    val graph = SzpFp32CodecContracts.roundTrip()
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }
}
