/*
 * ReMoZ | manifest | MgardFp32ZstdNativeGraphSpec
 *
 * - Bind Zstd's opaque payload to the exact SInt64 byte grammar.
 * - Publish reciprocal contracts and direct two-node graphs.
 */

package modularhwcomp.manifest

import chisel3.stage.ChiselStage
import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.mgard.{
  MgardFp32ZstdCompressor64,
  MgardFp32ZstdDecompressor64
}
import org.scalatest.flatspec.AnyFlatSpec

/** Static elaboration, contract, and native-connectivity checks for MGARD. */
class MgardFp32ZstdNativeGraphSpec extends AnyFlatSpec {
  behavior of "complete MGARD FP32 compressed-Zstd profile"

  it should "bind Zstd's opaque payload to the exact SInt64 byte grammar" in {
    val rawFormat = ScalarFormatLittleEndian.byteFormatIdentity(
      ScalarFormat.SInt(64))
    val encoder = ZstdCompressedBackendContracts.encoderForRawFormat(rawFormat)
    val decoder = ZstdCompressedBackendContracts.decoderForRawFormat(rawFormat)
    assert(encoder.inputs.find(_.name == "in").exists(
      _.payload == PayloadType.Bytes(1, Some(rawFormat))))
    assert(decoder.outputs.find(_.name == "out").exists(
      _.payload == PayloadType.Bytes(1, Some(rawFormat))))
    assert(CategoryContractPolicy.validate(encoder).isEmpty)
    assert(CategoryContractPolicy.validate(decoder).isEmpty)
  }

  it should "publish reciprocal contracts and direct two-node graphs" in {
    val forwardContract = MgardFp32ZstdCodecContracts.compressor
    val inverseContract = MgardFp32ZstdCodecContracts.decompressor
    assert(forwardContract.inverse.contains(inverseContract.identity))
    assert(inverseContract.inverse.contains(forwardContract.identity))
    assert(CategoryContractPolicy.validate(forwardContract).isEmpty)
    assert(CategoryContractPolicy.validate(inverseContract).isEmpty)

    val forward = MgardFp32ZstdInstanceGraphs.compressor
    val inverse = MgardFp32ZstdInstanceGraphs.decompressor
    assert(forward.isRight, forward.left.toOption.getOrElse(Vector.empty).mkString("; "))
    assert(inverse.isRight, inverse.left.toOption.getOrElse(Vector.empty).mkString("; "))
    assert(forward.toOption.get.isFullyNative)
    assert(inverse.toOption.get.isFullyNative)
    assert(forward.toOption.get.nodeCount == 2 && forward.toOption.get.edgeCount == 1)
    assert(inverse.toOption.get.nodeCount == 2 && inverse.toOption.get.edgeCount == 1)
  }

  it should "elaborate both hardware tops with the exact AMD blackbox ports" in {
    val forward = (new ChiselStage).emitChirrtl(new MgardFp32ZstdCompressor64)
    val inverse = (new ChiselStage).emitChirrtl(new MgardFp32ZstdDecompressor64)
    assert(forward.contains("MgardFp32ZstdCompressor64"))
    assert(forward.contains("amdZstdCompressCore"))
    assert(inverse.contains("MgardFp32ZstdDecompressor64"))
    assert(inverse.contains("amdZstdDecompressCore"))
  }
}
