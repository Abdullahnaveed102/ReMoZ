/*
 * ReMoZ | manifest | EntropyModuleManifestSpec
 *
 * - Connect a matching Huffman pair and reject incompatible domains.
 * - Connect histograms through the explicit codebook builder.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks the reusable entropy boundary into typed graph-composition checks. */
class EntropyModuleManifestSpec extends AnyFlatSpec {
  behavior of "generic entropy module manifests"

  it should "connect a matching Huffman pair and reject incompatible domains" in {
    import ImplementedModuleManifests._
    import ReuseScope._

    val histogram = boundedSymbolHistogram(16, 64, 16)
    val encoder = huffmanPrefixEncoder(16, 64, 16, 16)
    val decoder = huffmanPrefixDecoder(16, 64, 16, 16)
    val wrongWidthEncoder = huffmanPrefixEncoder(8, 64, 16, 16)
    val wrongCapacityDecoder = huffmanPrefixDecoder(16, 128, 16, 16)

    assert(CompositionRules.connect(
      encoder, "out", decoder, "in") == Right(()))
    assert(CompositionRules.connect(
      decoder, "out", encoder, "in") == Right(()))
    assert(CompositionRules.connect(
      decoder, "out", wrongWidthEncoder, "in").isLeft)
    assert(
      encoder.inputs.find(_.name == "codebook").get.domain !=
        wrongCapacityDecoder.inputs.find(_.name == "codebook").get.domain
    )

    assert(histogram.reuseScope == GenericPrimitive)
    assert(encoder.reuseScope == GenericPrimitive)
    assert(decoder.reuseScope == GenericPrimitive)
    assert(encoder.inverse.contains(decoder.name))
    assert(decoder.inverse.contains(encoder.name))
  }

  it should "connect histograms through the explicit codebook builder" in {
    import ImplementedModuleManifests._
    import ReuseScope._

    val histogram = boundedSymbolHistogram(16, 64, 16)
    val builder =
      boundedHuffmanCodebookBuilder(16, 64, 16, 16, 16)
    val encoder = huffmanPrefixEncoder(16, 64, 16, 16)

    assert(CompositionRules.connect(
      histogram, "out", builder, "in") == Right(()))
    assert(CompositionRules.connect(
      builder, "out", encoder, "codebook") == Right(()))
    assert(CompositionRules.connect(
      histogram, "out", encoder, "codebook").isLeft)
    assert(builder.reuseScope == GenericPrimitive)
  }

  it should "expose narrow addressed loading with the same entropy boundary" in {
    import ImplementedModuleManifests._
    import ReuseScope._

    val addressed = huffmanPrefixEncoderAddressed(7, 64, 64, 63)
    val decoder = huffmanPrefixDecoder(7, 64, 64, 63)
    val wrongDecoder = huffmanPrefixDecoder(8, 64, 64, 63)

    assert(CompositionRules.connect(
      addressed, "out", decoder, "in") == Right(()))
    assert(CompositionRules.connect(
      decoder, "out", addressed, "in") == Right(()))
    assert(CompositionRules.connect(
      wrongDecoder, "out", addressed, "in").isLeft)
    assert(addressed.inputs.map(_.name) == Vector("cfg", "entry", "in"))
    assert(addressed.reuseScope == GenericPrimitive)
    assert(addressed.inverse.isEmpty)
  }

  behavior of "SZ3 entropy adapter manifests"

  it should "require the family adapters around the generic Huffman pair" in {
    import ImplementedModuleManifests._
    import ReuseScope._

    val splitter = sz3QuantizedSampleSplitter
    val toEntropy = sz3QuantIndexToEntropySymbol
    val encoder = huffmanPrefixEncoder(16, 64, 16, 16)
    val decoder = huffmanPrefixDecoder(16, 64, 16, 16)
    val toIndex = sz3EntropySymbolToQuantIndex
    val joiner = sz3RecoverySampleJoiner

    assert(CompositionRules.connect(
      splitter, "index", toEntropy, "in") == Right(()))
    assert(CompositionRules.connect(
      toEntropy, "out", encoder, "in") == Right(()))
    assert(CompositionRules.connect(
      encoder, "out", decoder, "in") == Right(()))
    assert(CompositionRules.connect(
      decoder, "out", toIndex, "in") == Right(()))
    assert(CompositionRules.connect(
      toIndex, "out", joiner, "index") == Right(()))

    assert(toEntropy.reuseScope == FamilyCore("sz3"))
    assert(toIndex.reuseScope == FamilyCore("sz3"))
    assert(toEntropy.inverse.contains(toIndex.name))
    assert(toIndex.inverse.contains(toEntropy.name))
  }
}
