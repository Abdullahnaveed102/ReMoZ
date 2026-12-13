/*
 * ReMoZ | manifest | Sz3StagedCodecModuleManifestSpec
 *
 * - Classify numeric and little-endian adapters as generic.
 * - Connect the staged SZ3 recipes without erasing scope.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks generic-vs-recipe scope and exact staged-byte compatibility. */
class Sz3StagedCodecModuleManifestSpec extends AnyFlatSpec {
  behavior of "the complete bounded SZ3 staged codec manifests"

  it should "classify numeric and little-endian adapters as generic" in {
    import ReuseScope._
    import Sz3StagedCodecModuleManifests._

    val numberWriter = positiveUInt32ToBinary64
    val numberReader = positiveBinary64ToUInt32
    val byteWriter = fixedInt32LittleEndianSerializer(64)
    val byteReader = fixedInt32LittleEndianParser(64)

    assert(CompositionRules.connect(
      numberWriter, "out", numberReader, "in") == Right(()))
    assert(CompositionRules.connect(
      byteWriter, "out", byteReader, "in") == Right(()))
    assert(numberWriter.reuseScope == GenericPrimitive)
    assert(numberReader.reuseScope == GenericPrimitive)
    assert(byteWriter.reuseScope == GenericPrimitive)
    assert(byteReader.reuseScope == GenericPrimitive)
  }

  it should "connect the staged SZ3 recipes without erasing scope" in {
    import CorrectnessClass._
    import ReuseScope._
    import Sz3StagedCodecModuleManifests._

    val compressor =
      sz3SampleToStagedCompressor(64, 8192)
    val decompressor =
      sz3StagedToSampleDecompressor(64, 8192)

    assert(CompositionRules.connect(
      compressor, "out", decompressor, "in") == Right(()))
    assert(compressor.reuseScope == PipelineRecipe("sz3"))
    assert(decompressor.reuseScope == PipelineRecipe("sz3"))
    assert(compressor.correctness.isInstanceOf[AbsoluteErrorBound])
    assert(decompressor.correctness == Exact)
    assert(compressor.outputs.map(_.name) == Vector("info", "out"))
    assert(decompressor.outputs.map(_.name) ==
      Vector("info", "out"))
  }
}
