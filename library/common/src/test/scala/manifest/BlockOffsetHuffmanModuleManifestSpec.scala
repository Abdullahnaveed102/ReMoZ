/*
 * ReMoZ | manifest | BlockOffsetHuffmanModuleManifestSpec
 *
 * - Compose generic trees into exact BOH1 header and tree formats.
 * - Reject incompatible sample widths at both byte boundaries.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks BOH1 byte boundaries apart from the reusable entropy topology. */
class BlockOffsetHuffmanModuleManifestSpec extends AnyFlatSpec {
  behavior of "BlockOffsetHuffman manifests"

  it should "compose generic trees into exact BOH1 header and tree formats" in {
    import BlockOffsetHuffmanModuleManifests._
    import EntropyFormatModuleManifests._
    import ReuseScope._

    val builder = boundedSparseHuffmanTreeBuilderIterative(16, 4096, 128)
    val writer = treeSerializer(16, 4096, 128)
    val reader = treeParser(16, 4096, 128, 32)
    val headerWrite = headerSerializer(16)
    val headerRead = headerParser(16)
    val retention = retentionController(16, 4096, 64, 128, 32, signed = false)
    val offset = ImplementedModuleManifests.blockOffsetEncoder(16, 64, false)
    val histogram =
      ImplementedModuleManifests.boundedSparseSymbolHistogramIterative(
        16, 4096, 128)
    val complete = compressor(
      16, 4096, 64, 128, 32, 4, signed = false)
    val completeInverse = decompressor(
      16, 4096, 64, 128, 32, 4, signed = false)

    assert(CompositionRules.connect(builder, "out", writer, "in") == Right(()))
    assert(CompositionRules.connect(writer, "out", reader, "in") == Right(()))
    assert(CompositionRules.connect(
      headerWrite, "out", headerRead, "in") == Right(()))
    assert(CompositionRules.connect(
      headerRead, "out", headerWrite, "in") == Right(()))
    assert(CompositionRules.connect(
      offset, "out", retention, "in") == Right(()))
    assert(CompositionRules.connect(
      retention, "firstPass", histogram, "in") == Right(()))
    assert(CompositionRules.connect(
      complete, "out", completeInverse, "in") == Right(()))
    assert(retention.reuseScope == FamilyCore("blockoffsethuffman"))
    assert(builder.reuseScope == GenericPrimitive)
    assert(writer.reuseScope == FormatBoundary("blockoffsethuffman"))
    assert(reader.reuseScope == FormatBoundary("blockoffsethuffman"))
    assert(complete.reuseScope == PipelineRecipe("blockoffsethuffman"))
    assert(completeInverse.reuseScope ==
      PipelineRecipe("blockoffsethuffman"))
    assert(complete.inverse.contains("BlockOffsetHuffmanDecompressor"))
    assert(completeInverse.inverse.contains("BlockOffsetHuffmanCompressor"))
    assert(complete.outputs.contains(PortSchema(
      "out", FormatByteDomain(4, "BOH1-16-unsigned-v1"))))
  }

  it should "reject incompatible sample widths at both byte boundaries" in {
    import BlockOffsetHuffmanModuleManifests._

    assert(CompositionRules.connect(
      treeSerializer(16, 4096, 128), "out",
      treeParser(32, 4096, 128, 32), "in").isLeft)
    assert(CompositionRules.connect(
      headerParser(16), "out", headerSerializer(32), "in").isLeft)
  }
}
