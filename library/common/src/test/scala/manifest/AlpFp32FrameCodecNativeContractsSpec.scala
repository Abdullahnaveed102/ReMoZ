/*
 * ReMoZ | manifest | AlpFp32FrameCodecNativeContractsSpec
 *
 * - Publish reciprocal exact fixed-row-group boundaries.
 * - Form one direct project-ALP1 round-trip edge.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class AlpFp32FrameCodecNativeContractsSpec extends AnyFlatSpec {
  behavior of "complete ALP FP32 frame contracts"

  private def port(
      contract: ModuleContract,
      name: String): PortContract =
    contract.ports.find(_.name == name)
      .getOrElse(fail("missing port " + name))

  it should "publish reciprocal exact fixed-row-group boundaries" in {
    val compressor = AlpFp32FrameCodecContracts.compressor()
    val decompressor = AlpFp32FrameCodecContracts.decompressor()
    assert(compressor.correctness == CorrectnessClass.Exact)
    assert(decompressor.correctness == CorrectnessClass.Exact)
    assert(compressor.inverse.contains(decompressor.identity))
    assert(decompressor.inverse.contains(compressor.identity))
    assert(port(compressor, "out").payload ==
      AlpFp32FrameCodecContracts.bytes)
    assert(port(decompressor, "in").payload ==
      AlpFp32FrameCodecContracts.bytes)
    assert(CategoryContractPolicy.validate(compressor).isEmpty,
      CategoryContractPolicy.validate(compressor).mkString("; "))
    assert(CategoryContractPolicy.validate(decompressor).isEmpty,
      CategoryContractPolicy.validate(decompressor).mkString("; "))
    assert(ModuleRegistry.build(Vector(
      RegistryEntry(compressor),
      RegistryEntry(decompressor))).isRight)
  }

  it should "form one direct project-ALP1 round-trip edge" in {
    val graph = AlpFp32FrameCodecContracts.roundTrip()
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }

  it should "reject module identifiers outside UInt16" in {
    Vector(-1, 65536).foreach { moduleId =>
      assertThrows[IllegalArgumentException] {
        AlpFp32FrameCodecContracts.compressor(moduleId)
      }
      assertThrows[IllegalArgumentException] {
        AlpFp32FrameCodecContracts.decompressor(moduleId)
      }
    }
  }
}
