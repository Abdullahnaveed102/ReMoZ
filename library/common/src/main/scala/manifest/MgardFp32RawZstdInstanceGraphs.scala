/*
 * ReMoZ | manifest | MgardFp32RawZstdInstanceGraphs
 *
 * Strict native composition graphs for the MGARD bounded raw-Zstd profile.
 * - Methods: compressor, decompressor.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Strict native composition graphs for the MGARD bounded raw-Zstd profile. */
object MgardFp32RawZstdInstanceGraphs {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.mgard.fp32-raw-zstd-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.mgard.fp32-raw-zstd-decompressor")
  private val rawFormat = ScalarFormatLittleEndian.byteFormatIdentity(
    ScalarFormat.SInt(64))

  private def entry(key: String, contract: ModuleContract) =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def compressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val mgard = entry("mgard-raw", MgardFp32RawIndexCodecContracts.compressor)
    val zstd = entry("zstd-raw",
      ZstdRawFrameContracts.encoder(512, Some(rawFormat)))
    ModuleInstanceGraph.build(
      compressorIdentity, Vector(mgard, zstd),
      Vector(ModuleInstanceEdge(mgard.identity, "out", zstd.identity, "in")))
  }

  def decompressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val zstd = entry("zstd-raw",
      ZstdRawFrameContracts.decoder(512, Some(rawFormat)))
    val mgard = entry("mgard-raw", MgardFp32RawIndexCodecContracts.decompressor)
    ModuleInstanceGraph.build(
      decompressorIdentity, Vector(zstd, mgard),
      Vector(ModuleInstanceEdge(zstd.identity, "out", mgard.identity, "in")))
  }
}
