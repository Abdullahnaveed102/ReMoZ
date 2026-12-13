/*
 * ReMoZ | manifest | HpezFp32ProjectCodecNativeContractsSpec
 *
 * - Publish reciprocal strict project-container boundaries.
 * - Publish reciprocal compressed-Zstd graphs with typed edges.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import org.scalatest.flatspec.AnyFlatSpec

/** Conformance locks for the complete HPEZ project and compressed boundaries. */
class HpezFp32ProjectCodecNativeContractsSpec extends AnyFlatSpec {
  behavior of "complete HPEZ Q2 FP32 contracts"

  it should "publish reciprocal strict project-container boundaries" in {
    val forward = HpezFp32ProjectContainerContracts.builder
    val inverse = HpezFp32ProjectContainerContracts.decoder
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(forward.correctness.isInstanceOf[
      CorrectnessClass.AbsoluteErrorBound])
    assert(inverse.correctness == CorrectnessClass.Exact)
    assert(forward.elaborationParameters.exists(binding =>
      binding.name == "header-bytes" && binding.value == "72"))
    assert(CategoryContractPolicy.validate(forward).isEmpty)
    assert(CategoryContractPolicy.validate(inverse).isEmpty)
  }

  it should "publish reciprocal compressed-Zstd graphs with typed edges" in {
    val forward = HpezFp32ZstdCodecContracts.compressor
    val inverse = HpezFp32ZstdCodecContracts.decompressor
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(CategoryContractPolicy.validate(forward).isEmpty)
    assert(CategoryContractPolicy.validate(inverse).isEmpty)

    val forwardGraph = HpezFp32ZstdInstanceGraphs.compressor
    val inverseGraph = HpezFp32ZstdInstanceGraphs.decompressor
    assert(forwardGraph.isRight,
      forwardGraph.left.toOption.getOrElse(Vector.empty).mkString("; "))
    assert(inverseGraph.isRight,
      inverseGraph.left.toOption.getOrElse(Vector.empty).mkString("; "))
    assert(forwardGraph.toOption.get.nodeCount == 2)
    assert(forwardGraph.toOption.get.edgeCount == 1)
    assert(forwardGraph.toOption.get.isFullyNative)
    assert(inverseGraph.toOption.get.nodeCount == 2)
    assert(inverseGraph.toOption.get.edgeCount == 1)
    assert(inverseGraph.toOption.get.isFullyNative)
  }
}
