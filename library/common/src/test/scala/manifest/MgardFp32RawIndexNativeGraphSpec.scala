/*
 * ReMoZ | manifest | MgardFp32RawIndexNativeGraphSpec
 *
 * - Publish reciprocal bounded-forward and exact-inverse contracts.
 * - Build direct three-node native graphs in both directions.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Contract and connectivity checks for the complete raw-index MGARD boundary. */
class MgardFp32RawIndexNativeGraphSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 raw-index native composition"

  it should "publish reciprocal bounded-forward and exact-inverse contracts" in {
    val forward = MgardFp32RawIndexCodecContracts.compressor
    val inverse = MgardFp32RawIndexCodecContracts.decompressor
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(forward.correctness.isInstanceOf[
      CorrectnessClass.AbsoluteErrorBound])
    assert(inverse.correctness == CorrectnessClass.Exact)
    assert(forward.elaborationParameters.exists(binding =>
      binding.name == "payload-bytes" && binding.value == "512"))
    assert(CategoryContractPolicy.validate(forward).isEmpty)
    assert(CategoryContractPolicy.validate(inverse).isEmpty)
  }

  it should "build direct three-node native graphs in both directions" in {
    val forward = MgardFp32RawIndexInstanceGraphs.compressor
    val inverse = MgardFp32RawIndexInstanceGraphs.decompressor
    assert(forward.isRight, forward.left.toOption.getOrElse(Vector.empty).mkString("; "))
    assert(inverse.isRight, inverse.left.toOption.getOrElse(Vector.empty).mkString("; "))
    assert(forward.toOption.get.nodeCount == 3)
    assert(forward.toOption.get.edgeCount == 2)
    assert(inverse.toOption.get.nodeCount == 3)
    assert(inverse.toOption.get.edgeCount == 2)
  }
}
