/*
 * ReMoZ | manifest | PredictiveEscapeModuleManifestSpec
 *
 * - Connect mapper, generic split/join, and inverse at exact domains.
 * - Record signed configuration separately and reject side-width mismatches.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks PEH1 semantic wiring, width matching, and reuse classification. */
class PredictiveEscapeModuleManifestSpec extends AnyFlatSpec {
  behavior of "PredictiveEscape manifests"

  it should "connect mapper, generic split/join, and inverse at exact domains" in {
    import PredictiveEscapeModuleManifests._
    import ReuseScope._

    val map = mapper(16, signed = false, 4096)
    val addressedStore = frameStoreAddressed(16, signed = false, 4096)
    val split = denseSideSplitter(7, 16)
    val join = denseSideJoiner(7, 16)
    val recover = reconstructor(16, signed = false, 4096)

    assert(CompositionRules.connect(map, "out", split, "in") == Right(()))
    assert(CompositionRules.connect(
      map, "out", addressedStore, "in") == Right(()))
    assert(CompositionRules.connect(
      addressedStore, "dense", join, "dense") == Right(()))
    assert(CompositionRules.connect(
      addressedStore, "side", join, "side") == Right(()))
    assert(CompositionRules.connect(
      split, "dense", join, "dense") == Right(()))
    assert(CompositionRules.connect(
      split, "side", join, "side") == Right(()))
    assert(CompositionRules.connect(join, "out", recover, "in") == Right(()))
    assert(split.reuseScope == GenericPrimitive)
    assert(join.reuseScope == GenericPrimitive)
    assert(map.reuseScope == FamilyCore("predictiveescapehuffman"))
    assert(addressedStore.reuseScope == FamilyCore("predictiveescapehuffman"))
    assert(addressedStore.maxOutputPerInput.isEmpty)
    assert(recover.reuseScope == FamilyCore("predictiveescapehuffman"))
  }

  it should "record signed configuration separately and reject side-width mismatches" in {
    import PredictiveEscapeModuleManifests._

    assert(CompositionRules.connect(
      mapper(16, signed = false, 4096), "out",
      denseSideSplitter(7, 32), "in").isLeft)
    assert(CompositionRules.connect(
      denseSideJoiner(7, 16), "out",
      reconstructor(16, signed = true, 4096), "in") == Right(()))
    assert(
      mapper(16, signed = false, 4096).inputs.head.domain !=
      reconstructor(16, signed = true, 4096).inputs.head.domain)
  }

  it should "type-check storage, fixed-width coding, replay, and reconstruction" in {
    import PredictiveEscapeModuleManifests._
    import ReuseScope._

    val maxSamples = 64
    val metadataBits = 39
    val write = frameWriter(16, signed = false, maxSamples)
    val pack = fixedWidthFramePacker(
      7, 16, maxSamples, maxSamples, metadataBits)
    val unpack = fixedWidthFrameUnpacker(
      7, 16, maxSamples, maxSamples, metadataBits)
    val read = frameReader(16, signed = false, maxSamples)
    val recover = reconstructor(16, signed = false, maxSamples)

    assert(CompositionRules.connect(write, "out", pack, "in") == Right(()))
    assert(CompositionRules.connect(pack, "out", unpack, "in") == Right(()))
    assert(CompositionRules.connect(unpack, "out", read, "in") == Right(()))
    assert(CompositionRules.connect(read, "out", recover, "in") == Right(()))
    assert(CompositionRules.connect(
      read, "config", recover, "config") == Right(()))
    assert(pack.reuseScope == GenericPrimitive)
    assert(unpack.reuseScope == GenericPrimitive)
    assert(write.reuseScope == FamilyCore("predictiveescapehuffman"))
    assert(read.reuseScope == FamilyCore("predictiveescapehuffman"))
  }

  it should "reject fixed-width metadata and capacity mismatches" in {
    import PredictiveEscapeModuleManifests._

    assert(CompositionRules.connect(
      frameWriter(16, signed = false, 64), "out",
      fixedWidthFramePacker(7, 16, 64, 64, 38), "in").isLeft)
    assert(CompositionRules.connect(
      fixedWidthFrameUnpacker(7, 16, 32, 32, 38), "out",
      frameReader(16, signed = false, 64), "in").isLeft)
  }

  it should "type-check raw fallback and entropy candidate selection" in {
    import PredictiveEscapeModuleManifests._
    import ReuseScope._

    val rawWrite = rawFrameWriter(16, signed = false, 64)
    val rawRead = rawFrameReader(16, signed = false, 64)
    val analyze = entropyAnalyzer(
      16, signed = false, 64, maxCodeEntries = 64, maxCodeBits = 63)
    val select = candidateSelector(
      16, signed = false, 64, maxCodeEntries = 64, maxCodeBits = 63)

    assert(CompositionRules.connect(rawWrite, "out", rawRead, "in") == Right(()))
    assert(CompositionRules.connect(
      frameWriter(16, signed = false, 64), "out", analyze, "in") == Right(()))
    assert(CompositionRules.connect(analyze, "out", select, "in") == Right(()))
    assert(rawWrite.reuseScope == FamilyCore("predictiveescapehuffman"))
    assert(rawRead.reuseScope == FamilyCore("predictiveescapehuffman"))
    assert(analyze.reuseScope == FamilyCore("predictiveescapehuffman"))
    assert(select.reuseScope == FamilyCore("predictiveescapehuffman"))
  }

  it should "reject entropy analysis parameter mismatches" in {
    import PredictiveEscapeModuleManifests._

    assert(CompositionRules.connect(
      entropyAnalyzer(16, signed = false, 64, 64, 63), "out",
      candidateSelector(16, signed = false, 64, 32, 31), "in").isLeft)
    assert(CompositionRules.connect(
      frameWriter(16, signed = false, 64), "out",
      entropyAnalyzer(32, signed = false, 64, 64, 63), "in").isLeft)
  }


  it should "type-check shared addressed storage and direct entropy analysis" in {
    import PredictiveEscapeModuleManifests._
    import EntropyFormatModuleManifests._
    import ReuseScope._

    val store = frameStoreAddressed(16, signed = false, 4096)
    val client = entropyAnalyzerReadClient(
      16, signed = false, 4096, 128, 127)
    val connected = storedEntropyAnalyzer(
      16, signed = false, 4096, 128, 127)
    val select = candidateSelector(
      16, signed = false, 4096, 128, 127)
    val artifactStore =
      sparseHuffmanArtifactStoreAddressed(7, 4096, 128, 127, 32)
    val entropyCounter =
      sparseHuffmanEntropyBitCountAddressed(7, 4096, 128, 127, 32)
    val addressedSelect = candidateSelectorAddressed(
      16, signed = false, 4096, 128, 127, metadataBits = 32)

    assert(CompositionRules.connect(
      store, "descriptor", client, "descriptor") == Right(()))
    assert(CompositionRules.connect(
      store, "dense", client, "dense") == Right(()))
    assert(CompositionRules.connect(client, "out", select, "in") == Right(()))
    assert(CompositionRules.connect(
      connected, "out", select, "in") == Right(()))
    assert(CompositionRules.connect(
      artifactStore, "descriptor", addressedSelect, "descriptor") == Right(()))
    assert(CompositionRules.connect(
      entropyCounter, "out", addressedSelect, "entropy") == Right(()))
    assert(addressedSelect.reuseScope ==
      FamilyCore("predictiveescapehuffman"))
    assert(CompositionRules.connect(
      artifactStore, "treeOut", addressedSelect, "entropy").isLeft)
    assert(client.reuseScope == FamilyCore("predictiveescapehuffman"))
    assert(connected.reuseScope == FamilyCore("predictiveescapehuffman"))

    assert(CompositionRules.connect(
      frameStoreAddressed(16, signed = false, 64), "descriptor",
      client, "descriptor").isLeft)
    assert(CompositionRules.connect(
      frameStoreAddressed(16, signed = false, 4096), "descriptor",
      entropyAnalyzerReadClient(
        32, signed = false, 4096, 128, 127), "descriptor").isLeft)

    assert(CompositionRules.connect(
      frameStoreAddressed(16, signed = false, 4096), "dense",
      entropyAnalyzerReadClient(
        32, signed = false, 4096, 128, 127), "dense") == Right(()))
    assert(CompositionRules.connect(
      entropyAnalyzerReadClient(
        32, signed = false, 4096, 128, 127), "out",
      select, "in").isLeft)
  }

  it should "type-check the exact header and seven-bit tree format pairs" in {
    import PredictiveEscapeModuleManifests._
    import ReuseScope._

    val headerWrite = headerSerializer(16, signed = false, 64, 64, 63)
    val headerRead = headerParser(16, signed = false, 64, 64, 63)
    val build = headerBuilder(16, signed = false, 64, 64, 63)
    val treeWrite = treeSerializer(64, 64, 63)
    val treeRead = treeParser(64, 64, 63)

    assert(CompositionRules.connect(
      candidateSelector(16, signed = false, 64, 64, 63), "out",
      build, "selected") == Right(()))
    assert(CompositionRules.connect(
      build, "out", headerWrite, "in") == Right(()))
    assert(CompositionRules.connect(
      headerWrite, "out", headerRead, "in") == Right(()))
    assert(CompositionRules.connect(
      treeWrite, "out", treeRead, "in") == Right(()))
    assert(headerWrite.maxOutputPerInput.contains(40))
    assert(treeWrite.maxOutputPerInput.contains(191))
    assert(headerWrite.reuseScope == FormatBoundary("predictiveescapehuffman"))
    assert(treeRead.reuseScope == FormatBoundary("predictiveescapehuffman"))
  }

  it should "reject PEH1 header datatype and tree-format mismatches" in {
    import PredictiveEscapeModuleManifests._

    assert(CompositionRules.connect(
      headerSerializer(16, signed = false, 64, 64, 63), "out",
      headerParser(32, signed = false, 64, 64, 63), "in").isLeft)
    assert(
      headerSerializer(16, signed = false, 64, 64, 63).inputs.head.domain !=
        headerParser(32, signed = false, 64, 64, 63).outputs.head.domain)
    assert(CompositionRules.connect(
      treeSerializer(64, 64, 63), "out",
      treeParser(64, 32, 31), "in") == Right(()))
    assert(
      treeSerializer(64, 64, 63).inputs.head.domain !=
        treeSerializer(64, 32, 31).inputs.head.domain)
  }

  it should "type-check all three exact payload pairs and their retained records" in {
    import PredictiveEscapeModuleManifests._
    import ReuseScope._

    val rawWrite = rawPayloadSerializer(16, signed = false, 64, 64, 63)
    val rawRead = rawPayloadParser(16, signed = false, 64, 64, 63)
    val fixedWrite = fixedPayloadSerializer(16, signed = false, 64, 64, 63)
    val fixedScheduled = fixedPayloadSerializerScheduled(
      16, signed = false, 64, 64, 63)
    val fixedRead = fixedPayloadParser(16, signed = false, 64, 64, 63)
    val fixedScheduledRead = fixedPayloadParserScheduled(
      16, signed = false, 64, 64, 63)
    val huffmanWrite = huffmanPayloadSerializer(
      16, signed = false, 64, 64, 63)
    val huffmanRead = huffmanPayloadParser(
      16, signed = false, 64, 64, 63)

    assert(CompositionRules.connect(
      rawFrameWriter(16, signed = false, 64), "out",
      rawWrite, "in") == Right(()))
    assert(CompositionRules.connect(
      rawWrite, "out", rawRead, "in") == Right(()))
    assert(CompositionRules.connect(
      rawRead, "out",
      rawFrameReader(16, signed = false, 64), "in") == Right(()))

    assert(CompositionRules.connect(
      fixedWidthFramePacker(7, 16, 64, 64, 39), "out",
      fixedWrite, "in") == Right(()))
    assert(CompositionRules.connect(
      fixedWrite, "out", fixedRead, "in") == Right(()))
    assert(CompositionRules.connect(
      fixedRead, "out",
      fixedWidthFrameUnpacker(7, 16, 64, 64, 39), "in") == Right(()))

    assert(CompositionRules.connect(
      frameWriter(16, signed = false, 64), "out",
      fixedScheduled, "in") == Right(()))
    assert(CompositionRules.connect(
      fixedScheduled, "out", fixedRead, "in") == Right(()))
    assert(fixedScheduled.outputs.head.domain ==
      fixedWrite.outputs.head.domain)
    assert(CompositionRules.connect(
      fixedScheduled, "out", fixedScheduledRead, "in") == Right(()))
    assert(CompositionRules.connect(
      fixedScheduledRead, "out",
      frameReader(16, signed = false, 64), "in") == Right(()))
    assert(fixedScheduled.inverse.contains(
      "PredictiveEscapeFixedPayloadParserScheduled"))
    assert(fixedScheduledRead.inverse.contains(
      "PredictiveEscapeFixedPayloadSerializerScheduled"))
    assert(fixedScheduled.reuseScope ==
      FormatBoundary("predictiveescapehuffman"))
    assert(fixedScheduled.reuseScope != GenericPrimitive)

    assert(CompositionRules.connect(
      frameWriter(16, signed = false, 64), "out",
      huffmanWrite, "frame") == Right(()))
    assert(CompositionRules.connect(
      entropyAnalyzer(16, signed = false, 64, 64, 63), "out",
      huffmanWrite, "analysis") == Right(()))
    assert(CompositionRules.connect(
      huffmanWrite, "out", huffmanRead, "in") == Right(()))
    assert(CompositionRules.connect(
      huffmanRead, "out",
      frameReader(16, signed = false, 64), "in") == Right(()))
    assert(huffmanWrite.reuseScope ==
      FormatBoundary("predictiveescapehuffman"))
  }

  it should "reject payload datatype, mode, and analysis mismatches" in {
    import PredictiveEscapeModuleManifests._

    assert(CompositionRules.connect(
      rawPayloadSerializer(16, signed = false, 64, 64, 63), "out",
      rawPayloadParser(32, signed = false, 64, 64, 63), "in").isLeft)
    assert(CompositionRules.connect(
      fixedPayloadSerializer(16, signed = false, 64, 64, 63), "out",
      huffmanPayloadParser(16, signed = false, 64, 64, 63), "in").isLeft)
    assert(CompositionRules.connect(
      fixedWidthFramePacker(7, 16, 64, 64, 39), "out",
      fixedPayloadSerializerScheduled(
        16, signed = false, 64, 64, 63), "in").isLeft)
    assert(CompositionRules.connect(
      frameWriter(32, signed = false, 64), "out",
      fixedPayloadSerializerScheduled(
        16, signed = false, 64, 64, 63), "in").isLeft)
    assert(CompositionRules.connect(
      fixedPayloadSerializerScheduled(
        16, signed = false, 64, 64, 63), "out",
      fixedPayloadParser(32, signed = false, 64, 64, 63), "in").isLeft)
    assert(CompositionRules.connect(
      entropyAnalyzer(16, signed = false, 64, 64, 63), "out",
      huffmanPayloadSerializer(
        16, signed = false, 64, 32, 31), "analysis").isLeft)
  }

  it should "type-check complete PEH1 file assembly and selected routing" in {
    import PredictiveEscapeModuleManifests._

    val assemble = fileAssembler(16, signed = false, 64, 64, 63)
    val route = fileRouter(16, signed = false, 64, 64, 63)
    val rawWrite = rawPayloadSerializer(16, signed = false, 64, 64, 63)
    val rawRead = rawPayloadParser(16, signed = false, 64, 64, 63)
    val fixedWrite = fixedPayloadSerializer(16, signed = false, 64, 64, 63)
    val fixedScheduled = fixedPayloadSerializerScheduled(
      16, signed = false, 64, 64, 63)
    val fixedRead = fixedPayloadParser(16, signed = false, 64, 64, 63)
    val fixedScheduledRead = fixedPayloadParserScheduled(
      16, signed = false, 64, 64, 63)
    val huffmanWrite = huffmanPayloadSerializer(
      16, signed = false, 64, 64, 63)
    val huffmanRead = huffmanPayloadParser(
      16, signed = false, 64, 64, 63)

    assert(CompositionRules.connect(
      headerBuilder(16, signed = false, 64, 64, 63), "out",
      assemble, "header") == Right(()))
    assert(CompositionRules.connect(
      assemble, "rawConfig", rawWrite, "cfg") == Right(()))
    assert(CompositionRules.connect(
      rawWrite, "out", assemble, "raw") == Right(()))
    assert(CompositionRules.connect(
      assemble, "fixedConfig", fixedWrite, "cfg") == Right(()))
    assert(CompositionRules.connect(
      fixedWrite, "out", assemble, "fixed") == Right(()))
    assert(CompositionRules.connect(
      assemble, "fixedConfig", fixedScheduled, "cfg") == Right(()))
    assert(CompositionRules.connect(
      frameWriter(16, signed = false, 64), "out",
      fixedScheduled, "in") == Right(()))
    assert(CompositionRules.connect(
      fixedScheduled, "out", assemble, "fixed") == Right(()))
    assert(CompositionRules.connect(
      assemble, "huffmanConfig", huffmanWrite, "cfg") == Right(()))
    assert(CompositionRules.connect(
      huffmanWrite, "out", assemble, "huffman") == Right(()))

    assert(CompositionRules.connect(
      assemble, "out", route, "in") == Right(()))
    assert(CompositionRules.connect(
      route, "rawConfig", rawRead, "cfg") == Right(()))
    assert(CompositionRules.connect(
      route, "raw", rawRead, "in") == Right(()))
    assert(CompositionRules.connect(
      route, "fixedConfig", fixedRead, "cfg") == Right(()))
    assert(CompositionRules.connect(
      route, "fixed", fixedRead, "in") == Right(()))
    assert(CompositionRules.connect(
      route, "fixedConfig", fixedScheduledRead, "cfg") == Right(()))
    assert(CompositionRules.connect(
      route, "fixed", fixedScheduledRead, "in") == Right(()))
    assert(CompositionRules.connect(
      route, "huffmanConfig", huffmanRead, "cfg") == Right(()))
    assert(CompositionRules.connect(
      route, "huffman", huffmanRead, "in") == Right(()))
  }

  it should "reject complete PEH1 file datatype and payload bypasses" in {
    import PredictiveEscapeModuleManifests._

    assert(CompositionRules.connect(
      fileAssembler(16, signed = false, 64, 64, 63), "out",
      fileRouter(32, signed = false, 64, 64, 63), "in").isLeft)
    assert(CompositionRules.connect(
      rawPayloadSerializer(16, signed = false, 64, 64, 63), "out",
      fileRouter(16, signed = false, 64, 64, 63), "in").isLeft)
  }

  it should "type-check the complete bounded PEH1 codec pair" in {
    import PredictiveEscapeModuleManifests._
    import CorrectnessClass._
    import ReuseScope._

    val encode = compressor(
      16, signed = false, 64, 64, 63, outBytes = 1)
    val decode = decompressor(
      16, signed = false, 64, 64, 63, inBytes = 1)

    assert(CompositionRules.connect(encode, "out", decode, "in") == Right(()))
    assert(encode.correctness == AbsoluteErrorBound("E"))
    assert(decode.correctness == AbsoluteErrorBound("E"))
    assert(encode.inverse.contains("PredictiveEscapeHuffmanDecompressor"))
    assert(decode.inverse.contains("PredictiveEscapeHuffmanCompressor"))
    assert(encode.reuseScope == PipelineRecipe("predictiveescapehuffman"))
    assert(decode.reuseScope == PipelineRecipe("predictiveescapehuffman"))
  }

  it should "reject complete PEH1 datatype and physical-width mismatches" in {
    import PredictiveEscapeModuleManifests._

    assert(CompositionRules.connect(
      compressor(16, signed = false, 64, 64, 63, outBytes = 1), "out",
      decompressor(32, signed = false, 64, 64, 63, inBytes = 1), "in").isLeft)
    assert(CompositionRules.connect(
      compressor(16, signed = false, 64, 64, 63, outBytes = 4), "out",
      decompressor(16, signed = false, 64, 64, 63, inBytes = 1), "in").isLeft)
  }
}
