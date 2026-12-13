/*
 * ReMoZ | manifest | ReuseScopeAndStorageManifestSpec
 *
 * - Distinguish generic primitives, family cores, formats, and pipeline recipes.
 * - Require family adapters around the generic stored-frame boundary.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks reuse taxonomy and the generic/SZ3 storage boundary into composition checks. */
class ReuseScopeAndStorageManifestSpec extends AnyFlatSpec {
  behavior of "manifest reuse scopes"

  it should "distinguish generic primitives, family cores, formats, and pipeline recipes" in {
    import ImplementedModuleManifests._
    import PredictiveEscapeModuleManifests.entropyAnalyzerAddressed
    import ReuseScope._

    assert(blockCollector(32, 64, signed = true).reuseScope == GenericPrimitive)
    assert(denseSideFrameWriter(16, 32, 64, 64).reuseScope == GenericPrimitive)
    assert(iterativeUnsignedDivider(32).reuseScope == GenericPrimitive)
    assert(lzGreedyTokenizer(64).reuseScope == FamilyCore("lz"))
    assert(streamVByteWidthClassifier(32).reuseScope == FamilyCore("streamvbyte"))
    assert(sz3LinearQuantizer.reuseScope == FamilyCore("sz3"))
    assert(sz3LinearQuantizerIterative.reuseScope == FamilyCore("sz3"))
    assert(szpMagnitudeBitWidth(64).reuseScope == FamilyCore("szp"))
    assert(zfpBlockCollector.reuseScope == FamilyCore("zfp"))
    assert(entropyAnalyzerAddressed(16, signed = false, 64, 64, 63)
      .reuseScope == FamilyCore("predictiveescapehuffman"))
    assert(lz4BlockSerializer(64).reuseScope == FormatBoundary("lz4"))
    assert(lz4BlockTokenParser(8).reuseScope == FormatBoundary("lz4"))
    assert(streamVByteHeaderSerializer(32).reuseScope == FormatBoundary("streamvbyte"))
    assert(snappyRawTokenParser(8).reuseScope == FormatBoundary("snappy"))
    assert(deltaVarIntCompressor(32, 4).reuseScope == PipelineRecipe("deltavarint"))
    assert(sz3TraversalCompressor(64).reuseScope == PipelineRecipe("sz3"))
    assert(zfpSimpleIntDecompressor(4).reuseScope == PipelineRecipe("zfp"))

    assert(GenericPrimitive.id == "generic")
    assert(FamilyCore("sz3").id == "family:sz3")
    assert(FormatBoundary("lz4").id == "format:lz4")
    assert(PipelineRecipe("zfp").id == "pipeline:zfp")
  }

  behavior of "dense/side storage manifests"

  it should "require family adapters around the generic stored-frame boundary" in {
    import ImplementedModuleManifests._
    import ReuseScope._

    val genericWriter64 = denseSideFrameWriter(16, 32, 64, 64)
    val genericReader64 = denseSideFrameReader(16, 32, 64, 64)
    val eagerReader64 = denseSideFrameReaderEagerCapture(16, 32, 64, 64)
    val addressedReader64 = denseSideFrameReaderAddressed(16, 32, 64, 64)
    val addressedStore64 =
      denseSideFrameStoreAddressed(16, 32, 64, 64)
    val genericReader128 = denseSideFrameReader(16, 32, 128, 128)
    val splitter = sz3QuantizedSampleSplitter
    val sz3Writer = sz3DenseSideFrameWriter(64)
    val sz3Reader = sz3DenseSideFrameReader(64)
    val sz3SyncStore = sz3DenseSideFrameStoreSyncMem(64)
    val joiner = sz3RecoverySampleJoiner

    assert(CompositionRules.connect(
      genericWriter64, "out", genericReader64, "in") == Right(()))
    assert(CompositionRules.connect(
      genericWriter64, "out", eagerReader64, "in") == Right(()))
    assert(CompositionRules.connect(
      genericWriter64, "out", addressedReader64, "in") == Right(()))
    assert(CompositionRules.connect(
      addressedStore64, "dense", genericWriter64, "dense") == Right(()))
    assert(CompositionRules.connect(
      addressedStore64, "side", genericWriter64, "side") == Right(()))
    assert(CompositionRules.connect(
      genericWriter64, "out", genericReader128, "in").isLeft)

    assert(CompositionRules.connect(
      splitter, "index", sz3Writer, "index") == Right(()))
    assert(CompositionRules.connect(
      splitter, "unpredictable", sz3Writer, "unpredictable") == Right(()))
    assert(CompositionRules.connect(
      sz3Writer, "out", sz3Reader, "in") == Right(()))
    assert(CompositionRules.connect(
      sz3Reader, "index", joiner, "index") == Right(()))
    assert(CompositionRules.connect(
      sz3Reader, "unpredictable", joiner, "unpredictable") == Right(()))
    assert(CompositionRules.connect(
      splitter, "index", sz3SyncStore, "index") == Right(()))
    assert(CompositionRules.connect(
      splitter, "unpredictable", sz3SyncStore, "unpredictable") == Right(()))
    assert(CompositionRules.connect(
      sz3SyncStore, "indexOut", joiner, "index") == Right(()))
    assert(CompositionRules.connect(
      sz3SyncStore, "unpredictableOut", joiner, "unpredictable") == Right(()))

    // The generic dense beat deliberately cannot impersonate an SZ3 index.
    assert(CompositionRules.connect(
      genericReader64, "dense", joiner, "index").isLeft)
    assert(eagerReader64.reuseScope == GenericPrimitive)
    assert(eagerReader64.inverse.contains(genericWriter64.name))
    assert(addressedReader64.inverse.isEmpty)
    assert(addressedStore64.reuseScope == GenericPrimitive)
    assert(addressedStore64.inverse.isEmpty)
    // Arbitrary rereads before release deliberately have no fixed output bound.
    assert(addressedStore64.maxOutputPerInput.isEmpty)
    assert(sz3Writer.reuseScope == FamilyCore("sz3"))
    assert(sz3Reader.reuseScope == FamilyCore("sz3"))
    assert(sz3SyncStore.reuseScope == FamilyCore("sz3"))
    assert(sz3Writer.inverse.contains(sz3Reader.name))
    assert(sz3Reader.inverse.contains(sz3Writer.name))
  }
}
