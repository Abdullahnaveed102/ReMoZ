/*
 * ReMoZ | manifest | SparseMapModuleManifestSpec
 *
 * - Type-check exact split-to-join reconstruction and format boundaries.
 * - Reject signedness, width, and format-domain mismatches.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks the generic/format/pipeline boundaries of the first new composition. */
class SparseMapModuleManifestSpec extends AnyFlatSpec {
  behavior of "SparseMap manifests"

  it should "type-check exact split-to-join reconstruction and format boundaries" in {
    import ReuseScope._
    import SparseMapModuleManifests._

    val split = zeroBitmapSplitter(16, 64, signed = false)
    val join = zeroBitmapJoiner(16, 64, signed = false)
    val compact = zeroBitmapCompactor(16, 64, signed = false)
    val blockWrite = blockSerializer(16, 64, signed = false)
    val blockRead = blockParser(16, 64, signed = false)
    val compress = compressor(16, 64, 4, signed = false)
    val decompress = decompressor(16, 64, 4, signed = false)

    assert(CompositionRules.connect(split, "out", join, "in") == Right(()))
    assert(CompositionRules.connect(
      blockWrite, "out", blockRead, "in") == Right(()))
    assert(CompositionRules.connect(
      headerSerializer(64), "out", headerParser(64), "in") == Right(()))
    assert(CompositionRules.connect(
      compress, "out", decompress, "in") == Right(()))

    assert(split.reuseScope == GenericPrimitive)
    assert(compact.reuseScope == GenericPrimitive)
    assert(compact.outputs.head.domain ==
      ZeroCompactedBlockDomain(16, 64, signed = false))
    assert(blockWrite.reuseScope == FormatBoundary("sparsemap"))
    assert(compress.reuseScope == PipelineRecipe("sparsemap"))
  }

  it should "reject signedness, width, and format-domain mismatches" in {
    import SparseMapModuleManifests._

    assert(CompositionRules.connect(
      zeroBitmapSplitter(16, 64, signed = false), "out",
      zeroBitmapJoiner(16, 64, signed = true), "in").isLeft)
    assert(CompositionRules.connect(
      blockSerializer(16, 64, signed = false), "out",
      blockParser(32, 64, signed = false), "in").isLeft)
    assert(CompositionRules.connect(
      compressor(16, 64, 4, signed = false), "out",
      decompressor(16, 64, 4, signed = true), "in").isLeft)
  }
}
