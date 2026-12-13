/*
 * ReMoZ | manifest | EntropyFormatModuleManifestSpec
 *
 * - Compose the reusable tree once into codebook and SZ3 metadata.
 * - Compose sparse symbols without erasing absolute values.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks generic/family/format separation into typed composition checks. */
class EntropyFormatModuleManifestSpec extends AnyFlatSpec {
  behavior of "entropy-build and SZ3 format manifests"

  it should "compose the reusable tree once into codebook and SZ3 metadata" in {
    import EntropyFormatModuleManifests._
    import ImplementedModuleManifests._
    import ReuseScope._

    val histogram = boundedSymbolHistogram(16, 64, 16)
    val build = boundedHuffmanBuildArtifactBuilder(16, 64, 16, 16, 16)
    val encoder = huffmanPrefixEncoder(16, 64, 16, 16)
    val preorder = sz3HuffmanTreePreorderAdapter(16, 64, 16)
    val serializer = sz3HuffmanTreeSerializer(64, 16)

    assert(CompositionRules.connect(
      histogram, "out", build, "in") == Right(()))
    assert(CompositionRules.connect(
      build, "codebook", encoder, "codebook") == Right(()))
    assert(CompositionRules.connect(
      build, "tree", preorder, "in") == Right(()))
    assert(CompositionRules.connect(
      preorder, "out", serializer, "in") == Right(()))

    assert(build.reuseScope == GenericPrimitive)
    assert(preorder.reuseScope == FormatBoundary("sz3"))
    assert(serializer.reuseScope == FormatBoundary("sz3"))
  }

  it should "compose sparse symbols without erasing absolute values" in {
    import EntropyFormatModuleManifests._
    import ImplementedModuleManifests._
    import ReuseScope._

    val histogram = boundedSparseSymbolHistogram(16, 64, 16)
    val pipelinedHistogram =
      boundedSparseSymbolHistogramPipelined(16, 64, 16)
    val iterativeHistogram =
      boundedSparseSymbolHistogramIterative(16, 64, 16)
    val build =
      boundedSparseHuffmanBuildArtifactBuilder(16, 64, 16, 16)
    val iterativeBuilder =
      boundedSparseHuffmanTreeBuilderIterative(16, 64, 16)
    val iterativeBuild =
      boundedSparseHuffmanBuildArtifactBuilderIterative(16, 64, 16, 16)
    val validator =
      boundedSparseHistogramRecordValidator(16, 64, 16)
    val validatedBuild =
      boundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
        16, 64, 16, 16
      )
    val parentTableConverter =
      huffmanTreeToCodebookParentTable(16, 64, 16, 16)
    val encoder = huffmanPrefixEncoder(16, 64, 16, 16)
    val counter = sparseHuffmanEntropyBitCount(16, 64, 16, 16)
    val artifactStore =
      sparseHuffmanArtifactStoreAddressed(7, 64, 16, 16, 32)
    val wideArtifactStore =
      sparseHuffmanArtifactStoreAddressed(16, 64, 16, 16, 32)
    val addressedCounter =
      sparseHuffmanEntropyBitCountAddressed(7, 64, 16, 16, 32)
    val storedCounter =
      sparseHuffmanArtifactStoredEntropyCounter(7, 64, 16, 16, 32)
    val streamedProducer =
      sparseHuffmanArtifactProducerStreamed(7, 64, 16, 16, 32)
    val producedStore =
      sparseHuffmanArtifactProducedStore(7, 64, 16, 16, 32)
    val addressedEncoder =
      huffmanPrefixEncoderAddressed(7, 64, 16, 16)
    val preorder = sz3HuffmanTreePreorderAdapter(16, 64, 16)
    val streamedHistogram =
      boundedSparseSymbolHistogramStreamed(7, 64, 16)
    val streamedBlockRamHistogram =
      boundedSparseSymbolHistogramStreamedBlockRam(7, 64, 16)
    val denseHistogram =
      denseAlphabetHistogramStreamed(7, 64, 128)
    val denseHistogramReference =
      boundedSparseSymbolHistogramStreamed(7, 64, 128)
    val symbolStreamArtifact =
      sparseHuffmanSymbolStreamArtifactStore(7, 64, 16, 16, 32)
    val blockRamSymbolStreamArtifact =
      sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(7, 64, 16, 16, 32)
    val addressedTree =
      sparseHuffmanTreePreorderAddressed(7, 64, 16, 32)
    val addressedPrefix =
      sparseHuffmanPrefixEncoderReadClient(7, 64, 16, 16, 32)
    val phaseScheduler =
      sparseHuffmanArtifactPhaseScheduler(7, 64, 16, 16, 32)

    assert(CompositionRules.connect(
      histogram, "out", build, "in") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "histogramOut", artifactStore, "histogram") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "treeOut", artifactStore, "tree") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "codebookOut", addressedEncoder, "entry") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "descriptor", addressedCounter, "descriptor") ==
        Right(()))
    assert(CompositionRules.connect(
      artifactStore, "histogramOut", addressedCounter, "histogram") ==
        Right(()))
    assert(CompositionRules.connect(
      artifactStore, "codebookOut", addressedCounter, "codebook") ==
        Right(()))
    assert(CompositionRules.connect(
      artifactStore, "descriptor", addressedTree, "descriptor") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "treeOut", addressedTree, "tree") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "descriptor", addressedPrefix, "descriptor") ==
        Right(()))
    assert(CompositionRules.connect(
      artifactStore, "codebookOut", addressedPrefix, "codebook") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "descriptor", phaseScheduler, "descriptor") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "histogramOut", phaseScheduler, "histogram") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "codebookOut", phaseScheduler, "codebook") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "treeOut", phaseScheduler, "tree") == Right(()))
    assert(phaseScheduler.reuseScope == ReuseScope.GenericPrimitive)
    assert(CompositionRules.connect(
      wideArtifactStore, "treeOut", addressedTree, "tree").isLeft)
    assert(CompositionRules.connect(
      wideArtifactStore, "codebookOut", addressedPrefix, "codebook").isLeft)
    assert(CompositionRules.connect(
      streamedProducer, "cfg", artifactStore, "cfg") == Right(()))
    assert(CompositionRules.connect(
      streamedProducer, "histogramOut", artifactStore, "histogram") ==
        Right(()))
    assert(CompositionRules.connect(
      streamedProducer, "treeOut", artifactStore, "tree") == Right(()))
    assert(CompositionRules.connect(
      streamedProducer, "codebookOut", artifactStore, "codebook") ==
        Right(()))
    assert(CompositionRules.connect(
      producedStore, "descriptor", addressedCounter, "descriptor") ==
        Right(()))
    assert(CompositionRules.connect(
      producedStore, "histogramOut", addressedCounter, "histogram") ==
        Right(()))
    assert(CompositionRules.connect(
      producedStore, "codebookOut", addressedCounter, "codebook") ==
        Right(()))
    assert(CompositionRules.connect(
      streamedBlockRamHistogram, "out", streamedProducer, "histogram") ==
        Right(()))
    assert(streamedBlockRamHistogram.inputs == streamedHistogram.inputs)
    assert(streamedBlockRamHistogram.outputs == streamedHistogram.outputs)
    assert(streamedBlockRamHistogram.reuseScope == GenericPrimitive)
    assert(denseHistogram.inputs == denseHistogramReference.inputs)
    assert(denseHistogram.outputs == denseHistogramReference.outputs)
    assert(denseHistogram.reuseScope == GenericPrimitive)
    assert(CompositionRules.connect(
      streamedHistogram, "out", streamedProducer, "histogram") == Right(()))
    assert(CompositionRules.connect(
      streamedHistogram, "summary", streamedProducer, "cfg").isLeft)
    assert(CompositionRules.connect(
      symbolStreamArtifact, "descriptor", addressedCounter, "descriptor") ==
        Right(()))
    assert(CompositionRules.connect(
      symbolStreamArtifact, "histogramOut", addressedCounter, "histogram") ==
        Right(()))
    assert(blockRamSymbolStreamArtifact.inputs == symbolStreamArtifact.inputs)
    assert(blockRamSymbolStreamArtifact.outputs == symbolStreamArtifact.outputs)
    assert(blockRamSymbolStreamArtifact.reuseScope == GenericPrimitive)
    assert(CompositionRules.connect(
      blockRamSymbolStreamArtifact, "descriptor", addressedCounter,
      "descriptor") == Right(()))
    assert(CompositionRules.connect(
      symbolStreamArtifact, "codebookOut", addressedCounter, "codebook") ==
        Right(()))
    assert(CompositionRules.connect(
      build, "codebook", encoder, "codebook") == Right(()))
    assert(CompositionRules.connect(
      histogram, "out", iterativeBuilder, "in") == Right(()))
    assert(CompositionRules.connect(
      histogram, "out", iterativeBuild, "in") == Right(()))
    assert(CompositionRules.connect(
      iterativeBuild, "codebook", encoder, "codebook") == Right(()))
    assert(CompositionRules.connect(
      iterativeBuild, "tree", preorder, "in") == Right(()))
    assert(CompositionRules.connect(
      histogram, "out", validator, "in") == Right(()))
    assert(CompositionRules.connect(
      pipelinedHistogram, "out", validator, "in") == Right(()))
    assert(CompositionRules.connect(
      iterativeHistogram, "out", validator, "in") == Right(()))
    assert(CompositionRules.connect(
      validator, "out", validatedBuild, "in") == Right(()))
    assert(CompositionRules.connect(
      validatedBuild, "codebook", encoder, "codebook") == Right(()))
    assert(CompositionRules.connect(
      validatedBuild, "tree", preorder, "in") == Right(()))
    assert(CompositionRules.connect(
      validatedBuild, "tree", parentTableConverter, "in") == Right(()))
    assert(CompositionRules.connect(
      parentTableConverter, "out", encoder, "codebook") == Right(()))
    assert(CompositionRules.connect(
      histogram, "out", counter, "histogram") == Right(()))
    assert(CompositionRules.connect(
      validatedBuild, "codebook", counter, "codebook") == Right(()))
    assert(artifactStore.reuseScope == GenericPrimitive)
    assert(wideArtifactStore.reuseScope == GenericPrimitive)
    assert(addressedCounter.reuseScope == GenericPrimitive)
    assert(storedCounter.reuseScope == GenericPrimitive)
    assert(streamedProducer.reuseScope == GenericPrimitive)
    assert(producedStore.reuseScope == GenericPrimitive)
    assert(streamedHistogram.reuseScope == GenericPrimitive)
    assert(symbolStreamArtifact.reuseScope == GenericPrimitive)
    assert(addressedTree.reuseScope == GenericPrimitive)
    assert(addressedPrefix.reuseScope == GenericPrimitive)
    assert(producedStore.inverse.isEmpty)
    assert(CompositionRules.connect(
      wideArtifactStore, "histogramOut", addressedCounter, "histogram").isLeft)
    assertThrows[IllegalArgumentException] {
      huffmanPrefixEncoderAddressed(16, 64, 16, 16)
    }
    assert(artifactStore.inverse.contains(artifactStore.name))
    assert(build.reuseScope == GenericPrimitive)
    assert(iterativeBuilder.reuseScope == GenericPrimitive)
    assert(iterativeBuild.reuseScope == GenericPrimitive)
    assert(validator.reuseScope == GenericPrimitive)
    assert(validatedBuild.reuseScope == GenericPrimitive)
    assert(parentTableConverter.reuseScope == GenericPrimitive)
    assert(histogram.reuseScope == GenericPrimitive)
    assert(pipelinedHistogram.reuseScope == GenericPrimitive)
    assert(iterativeHistogram.reuseScope == GenericPrimitive)
    assert(counter.reuseScope == GenericPrimitive)
  }

  it should "preserve explicit external Zstd and file-envelope boundaries" in {
    import EntropyFormatModuleManifests._
    import ReuseScope._

    val zstdWriter = sz3ExternalZstdWrapperWriter(4096, 2048)
    val zstdReader = sz3ExternalZstdWrapperReader(4096, 2048)
    val fileWriter = sz3FileEnvelopeWriter(4096, 256)
    val fileReader = sz3FileEnvelopeReader(4096, 256)

    assert(CompositionRules.connect(
      zstdWriter, "out", zstdReader, "in") == Right(()))
    assert(CompositionRules.connect(
      zstdWriter, "out", fileWriter, "payload") == Right(()))
    assert(CompositionRules.connect(
      fileWriter, "out", fileReader, "in") == Right(()))
    assert(CompositionRules.connect(
      fileReader, "payload", zstdReader, "in") == Right(()))
    assert(zstdWriter.reuseScope == FormatBoundary("sz3"))
    assert(fileReader.reuseScope == FormatBoundary("sz3"))
  }
}
