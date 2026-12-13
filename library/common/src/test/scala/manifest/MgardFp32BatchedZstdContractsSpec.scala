/*
 * ReMoZ | manifest | MgardFp32BatchedZstdContractsSpec
 *
 * - Publish reciprocal schema-valid 4,096-sample contracts.
 * - Elaborate both exact tops with the retained AMD boundaries.
 */

package modularhwcomp.manifest

import chisel3.stage.ChiselStage
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.pipelines.mgard.{
  MgardFp32BatchedZstdCompressor4096,
  MgardFp32BatchedZstdDecompressor4096
}
import org.scalatest.flatspec.AnyFlatSpec

class MgardFp32BatchedZstdContractsSpec extends AnyFlatSpec {
  behavior of "MGARD FP32 batched-Zstd public profile"

  it should "publish reciprocal schema-valid 4,096-sample contracts" in {
    val compressor = MgardFp32BatchedZstdCodecContracts.compressor
    val inverse = MgardFp32BatchedZstdCodecContracts.decompressor
    assert(compressor.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(compressor.identity))
    assert(CategoryContractPolicy.validate(compressor).isEmpty)
    assert(CategoryContractPolicy.validate(inverse).isEmpty)
    assert(compressor.elaborationParameters.exists(binding =>
      binding.name == "backend-batch-bytes" && binding.value == "32768"))
  }

  it should "elaborate both exact tops with the retained AMD boundaries" in {
    val compressor = (new ChiselStage).emitChirrtl(
      new MgardFp32BatchedZstdCompressor4096)
    val inverse = (new ChiselStage).emitChirrtl(
      new MgardFp32BatchedZstdDecompressor4096)
    assert(compressor.contains("MgardFp32BatchedZstdCompressor4096"))
    assert(compressor.contains("amdZstdCompressCore"))
    assert(inverse.contains("MgardFp32BatchedZstdDecompressor4096"))
    assert(inverse.contains("amdZstdDecompressCore"))
  }
}
