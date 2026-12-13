/*
 * ReMoZ | manifest | MgardFp32RawZstdNativeGraphSpec
 *
 * - Publish reciprocal valid contracts and fully native graphs.
 * - Elaborate both self-contained tops without an AMD blackbox.
 */

package modularhwcomp.manifest

import chisel3.stage.ChiselStage
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.pipelines.mgard.{
  MgardFp32RawZstdCompressor64,
  MgardFp32RawZstdDecompressor64
}
import org.scalatest.flatspec.AnyFlatSpec

/** Contract, strict-connectivity, and elaboration checks for corrected MGARD. */
class MgardFp32RawZstdNativeGraphSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 bounded raw-Zstd profile"

  it should "publish reciprocal valid contracts and fully native graphs" in {
    val compressor = MgardFp32RawZstdCodecContracts.compressor
    val decompressor = MgardFp32RawZstdCodecContracts.decompressor
    assert(compressor.inverse.contains(decompressor.identity))
    assert(decompressor.inverse.contains(compressor.identity))
    assert(CategoryContractPolicy.validate(compressor).isEmpty)
    assert(CategoryContractPolicy.validate(decompressor).isEmpty)

    val forward = MgardFp32RawZstdInstanceGraphs.compressor
    val inverse = MgardFp32RawZstdInstanceGraphs.decompressor
    assert(forward.isRight, forward.left.toOption.getOrElse(Vector.empty).mkString("; "))
    assert(inverse.isRight, inverse.left.toOption.getOrElse(Vector.empty).mkString("; "))
    assert(forward.toOption.get.isFullyNative)
    assert(inverse.toOption.get.isFullyNative)
    assert(forward.toOption.get.nodeCount == 2 && forward.toOption.get.edgeCount == 1)
    assert(inverse.toOption.get.nodeCount == 2 && inverse.toOption.get.edgeCount == 1)
  }

  it should "elaborate both self-contained tops without an AMD blackbox" in {
    val forward = (new ChiselStage).emitChirrtl(new MgardFp32RawZstdCompressor64)
    val inverse = (new ChiselStage).emitChirrtl(new MgardFp32RawZstdDecompressor64)
    assert(forward.contains("MgardFp32RawZstdCompressor64"))
    assert(forward.contains("ZstdRawFrameEncoder"))
    assert(!forward.contains("amdZstdCompressCore"))
    assert(inverse.contains("MgardFp32RawZstdDecompressor64"))
    assert(inverse.contains("ZstdRawFrameDecoder"))
    assert(!inverse.contains("amdZstdDecompressCore"))
  }
}
