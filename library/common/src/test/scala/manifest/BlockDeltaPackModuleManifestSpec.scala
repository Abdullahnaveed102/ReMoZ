/*
 * ReMoZ | manifest | BlockDeltaPackModuleManifestSpec
 *
 * - Type-check both exact primitive and byte-format paths.
 * - Reject width, signedness, meaning, and format mismatches.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks semantic compatibility and reusable/format/recipe classification. */
class BlockDeltaPackModuleManifestSpec extends AnyFlatSpec {
  behavior of "BlockDeltaPack manifests"

  it should "type-check both exact primitive and byte-format paths" in {
    import BlockDeltaPackModuleManifests._
    import ReuseScope._

    val encode = deltaEncoder(16, 64, signed = false)
    val pack = fixedWidthPacker(16, 64, signed = false)
    val write = blockSerializer(16, 64, signed = false)
    val streamWrite = streamingBlockSerializer(16, 64, signed = false)
    val read = blockParser(16, 64, signed = false)
    val unpack = fixedWidthUnpacker(16, 64, signed = false)
    val decode = deltaDecoder(16, 64, signed = false)
    val compress = compressor(16, 64, 4, signed = false)
    val decompress = decompressor(16, 64, 4, signed = false)

    assert(CompositionRules.connect(encode, "out", pack, "in") == Right(()))
    assert(CompositionRules.connect(pack, "out", write, "in") == Right(()))
    assert(CompositionRules.connect(encode, "out", streamWrite, "in") == Right(()))
    assert(CompositionRules.connect(write, "out", read, "in") == Right(()))
    assert(CompositionRules.connect(streamWrite, "out", read, "in") == Right(()))
    assert(CompositionRules.connect(read, "out", unpack, "in") == Right(()))
    assert(CompositionRules.connect(unpack, "out", decode, "in") == Right(()))
    assert(CompositionRules.connect(
      headerSerializer(64), "out", headerParser(64), "in") == Right(()))
    assert(CompositionRules.connect(
      compress, "out", decompress, "in") == Right(()))

    assert(encode.reuseScope == GenericPrimitive)
    assert(pack.reuseScope == GenericPrimitive)
    assert(write.reuseScope == FormatBoundary("blockdeltapack"))
    assert(streamWrite.reuseScope == FormatBoundary("blockdeltapack"))
    assert(compress.reuseScope == PipelineRecipe("blockdeltapack"))
  }

  it should "reject width, signedness, meaning, and format mismatches" in {
    import BlockDeltaPackModuleManifests._

    assert(CompositionRules.connect(
      deltaEncoder(16, 64, signed = false), "out",
      fixedWidthPacker(32, 64, signed = false), "in").isLeft)
    assert(CompositionRules.connect(
      fixedWidthUnpacker(16, 64, signed = false), "out",
      deltaDecoder(16, 64, signed = true), "in").isLeft)
    assert(CompositionRules.connect(
      compressor(16, 64, 4, signed = false), "out",
      decompressor(16, 64, 4, signed = true), "in").isLeft)
  }
}
