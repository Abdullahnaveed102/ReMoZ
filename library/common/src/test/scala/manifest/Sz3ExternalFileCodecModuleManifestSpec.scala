/*
 * ReMoZ | manifest | Sz3ExternalFileCodecModuleManifestSpec
 *
 * - Preserve explicit backend ports and the exact file boundary.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks the complete external-Zstd SZ3 recipes into the typed graph. */
class Sz3ExternalFileCodecModuleManifestSpec extends AnyFlatSpec {
  behavior of "the complete SZ3 external-file codec manifests"

  it should "preserve explicit backend ports and the exact file boundary" in {
    import CorrectnessClass._
    import ReuseScope._
    import Sz3ExternalFileCodecModuleManifests._

    val compressor =
      sz3SampleToExternalFileCompressor(64, 8192, 4096)
    val decompressor =
      sz3ExternalFileToSampleDecompressor(64, 8192, 4096)

    assert(CompositionRules.connect(
      compressor, "out", decompressor, "in") == Right(()))
    assert(compressor.inputs.map(_.name) ==
      Vector("cfg", "in", "zstdResponse", "zstdOutput"))
    assert(compressor.outputs.map(_.name) ==
      Vector("zstdRequest", "zstdInput", "zstdAbort", "out"))
    assert(decompressor.inputs.map(_.name) ==
      Vector("cfg", "in", "zstdResponse", "zstdOutput"))
    assert(decompressor.outputs.map(_.name) ==
      Vector("zstdRequest", "zstdInput", "zstdAbort", "out"))
    assert(compressor.correctness.isInstanceOf[AbsoluteErrorBound])
    assert(decompressor.correctness == Exact)
    assert(compressor.reuseScope == PipelineRecipe("sz3"))
    assert(decompressor.reuseScope == PipelineRecipe("sz3"))
  }
}
