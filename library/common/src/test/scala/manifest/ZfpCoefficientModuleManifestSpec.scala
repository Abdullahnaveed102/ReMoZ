/*
 * ReMoZ | manifest | ZfpCoefficientModuleManifestSpec
 *
 * - Accept the reversible coefficient chain and reject stage bypasses.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/**
  * Checks that the zfp coefficient, precision, and payload stages compose only in their
  * semantic order. These domains keep lifted, negabinary-mapped, precision-
  * annotated, five-bit-prefixed, and embedded records distinct at generator time.
  */
class ZfpCoefficientModuleManifestSpec extends AnyFlatSpec {
  behavior of "zfp coefficient module manifests"

  it should "accept the reversible coefficient chain and reject stage bypasses" in {
    import ImplementedModuleManifests._

    val scheduler = blockScheduler(32, 4, signed = true)
    val collector = zfpBlockCollector
    val lift = zfpReversibleLorenzoTransform
    val map = zfpNegabinaryMapper
    val detect = zfpReversiblePrecisionDetector
    val prefix = zfpPrecisionPrefixEncoder
    val encodePlanes = zfpEmbeddedBitPlaneEncoder
    val decodePlanes = zfpEmbeddedBitPlaneDecoder
    val serializeRecord = zfpEmbeddedRecordSerializer
    val packWords = lsbBitReservoirWriter(136, 64)
    val unpackWords = lsbBitReservoirReader(64, 64)
    val streamWriter = zfpEmbeddedStreamWriter
    val streamReader = zfpEmbeddedStreamReader
    val headerWriter = zfpHeaderSerializer
    val headerReader = zfpHeaderParser
    val parseRecord = zfpEmbeddedRecordParser
    val wordToByte = lsbWordToByteStream
    val byteToWord = byteStreamToLsbWord
    val fileWriter = zfpInt32FileWriter
    val fileReader = zfpInt32FileReader
    val compressor = zfpSimpleIntCompressor(4)
    val decompressor = zfpSimpleIntDecompressor(4)
    val parsePrefix = zfpPrecisionPrefixDecoder
    val strip = zfpPrecisionMetadataStripper
    val unmap = zfpNegabinaryUnmapper
    val inverseLift = zfpInverseReversibleLorenzoTransform
    val expander = zfpBlockExpander

    val legalEdges = Seq(
      (scheduler, collector),
      (collector, lift),
      (lift, map),
      (map, detect),
      (detect, prefix),
      (prefix, encodePlanes),
      (encodePlanes, decodePlanes),
      (encodePlanes, serializeRecord),
      (serializeRecord, packWords),
      (encodePlanes, streamWriter),
      (streamWriter, streamReader),
      (streamReader, decodePlanes),
      (headerWriter, headerReader),
      (encodePlanes, fileWriter),
      (fileWriter, wordToByte),
      (byteToWord, fileReader),
      (fileReader, decodePlanes),
      (parseRecord, decodePlanes),
      (compressor, decompressor),
      (decodePlanes, parsePrefix),
      (parsePrefix, strip),
      (strip, unmap),
      (unmap, inverseLift),
      (inverseLift, expander)
    )
    legalEdges.foreach { case (producer, consumer) =>
      assert(CompositionRules.connect(producer, "out", consumer, "in") == Right(()))
    }

    assert(CompositionRules.connect(
      parseRecord, "request", unpackWords, "request") == Right(()))
    assert(CompositionRules.connect(
      unpackWords, "out", parseRecord, "response") == Right(()))
    assert(CompositionRules.connect(fileWriter, "out", byteToWord, "in").isLeft)

    assert(CompositionRules.connect(lift, "out", detect, "in").isLeft)
    assert(CompositionRules.connect(map, "out", prefix, "in").isLeft)
    assert(CompositionRules.connect(encodePlanes, "out", parsePrefix, "in").isLeft)
    assert(CompositionRules.connect(prefix, "out", strip, "in").isLeft)
    assert(CompositionRules.connect(parsePrefix, "out", unmap, "in").isLeft)
    assert(CompositionRules.connect(
      blockScheduler(32, 4, signed = false), "out", collector, "in"
    ).isLeft)

    assert(map.inverse.contains(unmap.name))
    assert(prefix.inverse.contains(parsePrefix.name))
    assert(encodePlanes.inverse.contains(decodePlanes.name))
    assert(streamWriter.inverse.contains(streamReader.name))
    assert(headerWriter.inverse.contains(headerReader.name))
    assert(fileWriter.inverse.contains(fileReader.name))
    assert(wordToByte.inverse.contains(byteToWord.name))
    assert(compressor.inverse.contains(decompressor.name))
    assert(CompositionRules.connect(serializeRecord, "out", decodePlanes, "in").isLeft)
  }
}
