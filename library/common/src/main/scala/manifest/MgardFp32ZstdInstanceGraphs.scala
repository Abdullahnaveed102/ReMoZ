/*
 * ReMoZ | manifest | MgardFp32ZstdInstanceGraphs
 *
 * Explicit native MGARD raw-index and compressed-Zstd composition graphs.
 * - Methods: compressor, decompressor.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Explicit native MGARD raw-index and compressed-Zstd composition graphs. */
object MgardFp32ZstdInstanceGraphs {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.mgard.fp32-zstd-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.mgard.fp32-zstd-decompressor")
  private val rawFormat = ScalarFormatLittleEndian.byteFormatIdentity(
    ScalarFormat.SInt(64))

  private def entry(key: String, contract: ModuleContract) =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def compressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val mgard = entry("mgard-raw", MgardFp32RawIndexCodecContracts.compressor)
    val zstd = entry(
      "zstd",
      ZstdCompressedBackendContracts.encoderForRawFormat(rawFormat))
    ModuleInstanceGraph.build(
      compressorIdentity,
      Vector(mgard, zstd),
      Vector(ModuleInstanceEdge(mgard.identity, "out", zstd.identity, "in")))
  }

  def decompressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val zstd = entry(
      "zstd",
      ZstdCompressedBackendContracts.decoderForRawFormat(rawFormat))
    val mgard = entry("mgard-raw", MgardFp32RawIndexCodecContracts.decompressor)
    ModuleInstanceGraph.build(
      decompressorIdentity,
      Vector(zstd, mgard),
      Vector(ModuleInstanceEdge(zstd.identity, "out", mgard.identity, "in")))
  }
}
