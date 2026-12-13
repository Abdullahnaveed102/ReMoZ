/*
 * ReMoZ | manifest | SzxFp32CodecContractsSpec
 *
 * - Publish reciprocal bounded-forward and exact-inverse profiles.
 * - Form one fully native direct upstream-format edge.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the whole upstream SZx pair to exact native byte compatibility. */
class SzxFp32CodecContractsSpec extends AnyFlatSpec {
  behavior of "complete upstream SZx binary32 contracts"

  private def port(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.ports.find(_.name == name)
    .getOrElse(fail("missing port " + name))

  it should "publish reciprocal bounded-forward and exact-inverse profiles" in {
    val compressor = SzxFp32CodecContracts.compressor()
    val decompressor = SzxFp32CodecContracts.decompressor()
    assert(compressor.correctness.isInstanceOf[
      CorrectnessClass.AbsoluteErrorBound])
    assert(decompressor.correctness == CorrectnessClass.Exact)
    assert(compressor.inverse.contains(decompressor.identity))
    assert(decompressor.inverse.contains(compressor.identity))
    assert(port(compressor, "out").payload ==
      SzxFp32BlockedStreamContracts.bytes)
    assert(port(decompressor, "in").payload ==
      SzxFp32BlockedStreamContracts.bytes)
    assert(CategoryContractPolicy.validate(compressor).isEmpty,
      CategoryContractPolicy.validate(compressor).mkString("; "))
    assert(CategoryContractPolicy.validate(decompressor).isEmpty,
      CategoryContractPolicy.validate(decompressor).mkString("; "))
  }

  it should "form one fully native direct upstream-format edge" in {
    val graph = SzxFp32CodecContracts.roundTrip()
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }

  it should "reject unsupported public capacities" in {
    Vector(0, 127, 129, 4097).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        SzxFp32CodecContracts.compressor(capacity)
      }
      assertThrows[IllegalArgumentException] {
        SzxFp32CodecContracts.decompressor(capacity)
      }
    }
  }
}
