/*
 * ReMoZ | manifest | QuantizedSparseMapModuleManifestSpec
 *
 * - Connect exact same-width header and block boundaries.
 * - Classify reusable arithmetic, family composition, and full recipes.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks QSM1 width compatibility and its codec-specific format scope. */
class QuantizedSparseMapModuleManifestSpec extends AnyFlatSpec {
  behavior of "QuantizedSparseMap manifests"

  it should "connect exact same-width header and block boundaries" in {
    import QuantizedSparseMapModuleManifests._
    import ReuseScope._

    val headerWrite = headerSerializer(16, 64)
    val headerRead = headerParser(16, 64)
    val blockWrite = blockSerializer(16, 64)
    val blockRead = blockParser(16, 64)

    assert(CompositionRules.connect(
      headerWrite, "out", headerRead, "in") == Right(()))
    assert(CompositionRules.connect(
      blockWrite, "out", blockRead, "in") == Right(()))
    assert(headerWrite.reuseScope == FormatBoundary("qsm1"))
    assert(blockRead.reuseScope == FormatBoundary("qsm1"))
  }

  it should "classify reusable arithmetic, family composition, and full recipes" in {
    import QuantizedSparseMapModuleManifests._
    import ReuseScope._

    val quantize = zeroAnchorQuantizer(16, 64)
    val dequantize = zeroAnchorDequantizer(16, 64)
    val encode = blockEncoder(16, 64)
    val decode = blockDecoder(16, 64)
    val compress = compressor(16, 64, 4)
    val decompress = decompressor(16, 64, 4)

    assert(CompositionRules.connect(
      quantize, "out", dequantize, "in") == Right(()))
    assert(CompositionRules.connect(
      encode, "out", decode, "in") == Right(()))
    assert(CompositionRules.connect(
      compress, "out", decompress, "in") == Right(()))
    assert(quantize.reuseScope == GenericPrimitive)
    assert(encode.reuseScope == FamilyCore("quantizedsparsemap"))
    assert(compress.reuseScope == PipelineRecipe("quantizedsparsemap"))
  }

  it should "reject block-format width mismatches" in {
    import QuantizedSparseMapModuleManifests._

    assert(CompositionRules.connect(
      blockSerializer(16, 64), "out",
      blockParser(32, 64), "in").isLeft)
    assert(CompositionRules.connect(
      headerSerializer(16, 64), "out",
      headerParser(32, 64), "in").isLeft)
  }
}
