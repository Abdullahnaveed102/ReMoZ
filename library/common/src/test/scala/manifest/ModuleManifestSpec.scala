/*
 * ReMoZ | manifest | ModuleManifestSpec
 *
 * - Accept the complete Delta-VarInt forward and inverse chains.
 * - Type the generic scalar little-endian serializer.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Confirms legal graph edges and rejects physical-width-only coincidences. */
class ModuleManifestSpec extends AnyFlatSpec {
  behavior of "ModuleManifest composition rules"

  it should "accept the complete Delta-VarInt forward and inverse chains" in {
    import ImplementedModuleManifests._

    val delta = deltaEncoder(32)
    val zigzag = zigZagEncoder(33)
    val uleb = uleb128Encoder(33)
    val packer = bytePacker(4)
    val unpacker = byteUnpacker(4)
    val ulebInverse = uleb128Decoder(33)
    val zigzagInverse = zigZagDecoder(33)
    val deltaInverse = deltaDecoder(32)

    assert(CompositionRules.connect(delta, "out", zigzag, "in") == Right(()))
    assert(CompositionRules.connect(zigzag, "out", uleb, "in") == Right(()))
    assert(CompositionRules.connect(uleb, "out", packer, "in") == Right(()))
    assert(CompositionRules.connect(packer, "out", unpacker, "in") == Right(()))
    assert(CompositionRules.connect(unpacker, "out", ulebInverse, "in") == Right(()))
    assert(CompositionRules.connect(ulebInverse, "out", zigzagInverse, "in") == Right(()))
    assert(CompositionRules.connect(zigzagInverse, "out", deltaInverse, "in") == Right(()))
  }

  it should "type the generic scalar little-endian serializer" in {
    import ImplementedModuleManifests._
    import ReuseScope._

    val serializer =
      scalarSampleLittleEndianSerializer(16, signed = false)
    val parser =
      scalarSampleLittleEndianParser(16, signed = false)
    assert(serializer.inputs == Vector(PortSchema(
      "in", SampleDomain(16, 1, signed = false))))
    assert(serializer.outputs == Vector(PortSchema(
      "out", ByteDomain(1))))
    assert(CompositionRules.connect(
      serializer, "out", parser, "in") == Right(()))
    assert(parser.outputs.map(_.domain) ==
      serializer.inputs.map(_.domain))
    assert(serializer.inverse.contains("ScalarSampleLittleEndianParser"))
    assert(parser.inverse.contains("ScalarSampleLittleEndianSerializer"))
    assert(serializer.correctness == CorrectnessClass.Exact)
    assert(serializer.maxOutputPerInput.contains(2))
    assert(serializer.reuseScope == GenericPrimitive)
  }

  it should "reject equal-width streams with different semantic domains" in {
    import ImplementedModuleManifests._

    val invalid = CompositionRules.connect(
      deltaEncoder(32), "out", uleb128Encoder(33), "in")
    assert(invalid.isLeft)
    assert(invalid.left.toOption.get.contains("incompatible domains"))
  }

  it should "accept the shared block path and reject signedness mismatches" in {
    import ImplementedModuleManifests._

    val scheduler = blockScheduler(32, 8, signed = true)
    val collector = blockCollector(32, 8, signed = true)
    val minMax = blockMinMax(32, 8, signed = true)
    val width = bitWidthDetector(32, 8, signed = true)
    val offsets = blockOffsetEncoder(32, 8, signed = true)
    val packer = fixedWidthBlockPacker(32, 8, signed = true)
    val unpacker = fixedWidthBlockUnpacker(32, 8, signed = true)
    val reconstruct = blockOffsetDecoder(32, 8, signed = true)

    val edges = Seq(
      CompositionRules.connect(scheduler, "out", collector, "in"),
      CompositionRules.connect(collector, "out", minMax, "in"),
      CompositionRules.connect(minMax, "out", width, "in"),
      CompositionRules.connect(width, "out", offsets, "in"),
      CompositionRules.connect(offsets, "out", packer, "in"),
      CompositionRules.connect(packer, "out", unpacker, "in"),
      CompositionRules.connect(unpacker, "out", reconstruct, "in")
    )

    assert(edges.forall(_ == Right(())))
    assert(CompositionRules.connect(
      scheduler,
      "out",
      blockCollector(32, 8, signed = false),
      "in"
    ).isLeft)
  }

  it should "type-check the SZx format boundaries and complete error-bounded codec" in {
    import ImplementedModuleManifests._

    assert(CompositionRules.connect(
      blockOffsetDecoder(16, 8, signed = false), "out",
      blockExpander(16, 8, signed = false), "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      szxHeaderSerializer(8), "out", szxHeaderParser(8), "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      szxBlockSerializer(16, 8), "out", szxBlockParser(16, 8), "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      szxSimpleIntCompressor(16, 8, 4), "out",
      szxSimpleIntDecompressor(16, 8, 4), "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      szxSimpleIntCompressor(16, 8, 4), "out", byteUnpacker(4), "in"
    ).isLeft)
  }
  it should "keep exact offsets and rounded quantization indices semantically separate" in {
    import ImplementedModuleManifests._

    val minMax = blockMinMax(16, 8, signed = false)
    val quantizer = blockStepQuantizer(16, 8)
    val packer = fixedWidthBlockPacker(
      16, 8, signed = false, meaning = "rounded-step-index"
    )
    val unpacker = fixedWidthBlockUnpacker(
      16, 8, signed = false, meaning = "rounded-step-index"
    )
    val dequantizer = blockStepDequantizer(16, 8)

    assert(CompositionRules.connect(minMax, "out", quantizer, "in") == Right(()))
    assert(CompositionRules.connect(quantizer, "out", packer, "in") == Right(()))
    assert(CompositionRules.connect(packer, "out", unpacker, "in") == Right(()))
    assert(CompositionRules.connect(unpacker, "out", dequantizer, "in") == Right(()))

    assert(CompositionRules.connect(
      blockOffsetEncoder(16, 8, signed = false), "out", packer, "in"
    ).isLeft)
    assert(CompositionRules.connect(
      unpacker, "out", blockOffsetDecoder(16, 8, signed = false), "in"
    ).isLeft)
  }

  it should "type-check the complete StreamVByte format path and its layout boundary" in {
    import ImplementedModuleManifests._

    val classifier32 = streamVByteWidthClassifier(32)
    val packer32 = streamVByteControlKeyPacker(32)
    val emitter32 = streamVByteDataGroupEmitter(32)
    val writer32 = streamVByteLayoutWriter(32)
    val reader32 = streamVByteLayoutReader(32)
    val splitter32 = streamVByteEncodedGroupSplitter(32)
    val parser32 = streamVByteControlKeyParser(32)
    val assembler32 = streamVByteValueAssembler(32)

    assert(CompositionRules.connect(classifier32, "out", packer32, "in") == Right(()))
    assert(CompositionRules.connect(packer32, "out", emitter32, "in") == Right(()))
    assert(CompositionRules.connect(emitter32, "out", writer32, "in") == Right(()))
    assert(CompositionRules.connect(writer32, "out", reader32, "in") == Right(()))
    assert(CompositionRules.connect(reader32, "out", splitter32, "in") == Right(()))
    assert(CompositionRules.connect(splitter32, "key", parser32, "in") == Right(()))
    assert(CompositionRules.connect(splitter32, "data", assembler32, "data") == Right(()))
    assert(CompositionRules.connect(
      parser32, "out", assembler32, "control"
    ) == Right(()))
    assert(CompositionRules.connect(
      streamVByteHeaderSerializer(32), "out",
      streamVByteHeaderParser(32), "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      streamVByteSimpleIntCompressor(32, 4), "out",
      streamVByteSimpleIntDecompressor(32, 4), "in"
    ) == Right(()))

    assert(CompositionRules.connect(
      streamVByteWidthClassifier(16), "out", packer32, "in"
    ).isLeft)
    assert(CompositionRules.connect(packer32, "out", parser32, "in").isLeft)
    assert(CompositionRules.connect(emitter32, "out", assembler32, "data").isLeft)
    assert(CompositionRules.connect(writer32, "out", parser32, "in").isLeft)
    assert(emitter32.outputs.head.domain == StreamVByteEncodedGroupDomain(32))
    assert(assembler32.inputs.find(_.name == "data").get.domain ==
      StreamVByteDataGroupDomain(32))
  }

  it should "type-check every SZp arithmetic, block, format, and complete-codec edge" in {
    import ImplementedModuleManifests._

    val quant = szpRationalQuantizer(16)
    val delta = szpQuantizedDeltaEncoder
    val split = szpSignMagnitudeSplitter
    val collect = szpBlockCollector(8)
    val width = szpMagnitudeBitWidth(8)
    val signs = szpSignPacker(8)
    val magnitudes = szpMagnitudePacker(8)
    val blockBytes = szpBlockSerializer(8)
    val blockParse = szpBlockParser(8)
    val magnitudesInverse = szpMagnitudeUnpacker(8)
    val signsInverse = szpSignUnpacker(8)
    val expand = szpBlockExpander(8)
    val join = szpSignMagnitudeJoiner
    val deltaInverse = szpQuantizedDeltaDecoder
    val dequant = szpRationalDequantizer(16)

    val edges = Seq(
      CompositionRules.connect(quant, "out", delta, "in"),
      CompositionRules.connect(delta, "out", split, "in"),
      CompositionRules.connect(split, "out", collect, "in"),
      CompositionRules.connect(collect, "out", width, "in"),
      CompositionRules.connect(width, "out", signs, "in"),
      CompositionRules.connect(signs, "out", magnitudes, "in"),
      CompositionRules.connect(magnitudes, "out", blockBytes, "in"),
      CompositionRules.connect(blockBytes, "out", blockParse, "in"),
      CompositionRules.connect(blockParse, "out", magnitudesInverse, "in"),
      CompositionRules.connect(magnitudesInverse, "out", signsInverse, "in"),
      CompositionRules.connect(signsInverse, "out", expand, "in"),
      CompositionRules.connect(expand, "out", join, "in"),
      CompositionRules.connect(join, "out", deltaInverse, "in"),
      CompositionRules.connect(deltaInverse, "out", dequant, "in")
    )
    assert(edges.forall(_ == Right(())))
    assert(CompositionRules.connect(
      szpHeaderSerializer(16, 8), "out", szpHeaderParser(16, 8), "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      szpSimpleIntCompressor(16, 8, 4), "out",
      szpSimpleIntDecompressor(16, 8, 4), "in"
    ) == Right(()))

    assert(CompositionRules.connect(
      signs, "out", fixedWidthBlockPacker(32, 8, signed = false), "in"
    ).isLeft)
    assert(CompositionRules.connect(
      szpBlockSerializer(4), "out", blockParse, "in"
    ).isLeft)
    assert(CompositionRules.connect(
      szpSimpleIntCompressor(16, 8, 4), "out",
      szpSimpleIntDecompressor(32, 8, 4), "in"
    ).isLeft)
  }

  it should "type-check shared LZ semantics without confusing tokens and byte streams" in {
    import ImplementedModuleManifests._

    val literals = lzLiteralRunPacker(8)
    val history = lzHistoryReplay(8)
    val windows = lzFourByteWindowAssembler
    val candidate = lzFourByteCandidateTable
    val comparisons = lzSourceHistoryCompareScheduler
    val extender = lzGreedyMatchExtender
    val sequences = lzSequenceScheduler(8)
    val tokenizer = lzGreedyTokenizer(8)

    assert(CompositionRules.connect(literals, "out", history, "in") == Right(()))
    assert(CompositionRules.connect(
      byteUnpacker(4), "out", windows, "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      windows, "out", candidate, "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      comparisons, "out", extender, "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      sequences, "out", history, "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      tokenizer, "out", history, "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      byteUnpacker(4), "out", literals, "in"
    ) == Right(()))
    assert(CompositionRules.connect(
      history, "out", bytePacker(4), "in"
    ) == Right(()))

    assert(CompositionRules.connect(
      lzLiteralRunPacker(4), "out", history, "in"
    ).isLeft)
    assert(CompositionRules.connect(candidate, "out", history, "in").isLeft)
    assert(CompositionRules.connect(extender, "out", history, "in").isLeft)
    assert(CompositionRules.connect(
      lzGreedyTokenizer(4), "out", history, "in"
    ).isLeft)
    assert(CompositionRules.connect(
      candidate, "out", comparisons, "probe"
    ).isLeft)
    assert(candidate.outputs.head.domain == LzCandidateDomain)
    assert(comparisons.inputs.head.domain == LzProbeDomain)
    assert(extender.outputs.head.domain == LzMatchDecisionDomain)
    assert(sequences.inputs.head.domain == LzSequenceDecisionDomain)
  }

  it should "type-check the modular LZ4 format and complete inverse path" in {
    import ImplementedModuleManifests._

    val tokenizer = lzGreedyTokenizer(8)
    val adapter = lz4TokenSequenceAdapter(8, 64)
    val serializer = lz4BlockSerializer(64)
    val writer = lz4ContainerWriter
    val reader = lz4ContainerReader
    val parser = lz4BlockParser(64)
    val directParser = lz4BlockTokenParser(8)
    val expander = lz4SequenceTokenExpander(64, 8)
    val history = lzHistoryReplay(8)

    val edges = Seq(
      CompositionRules.connect(tokenizer, "out", adapter, "in"),
      CompositionRules.connect(adapter, "out", serializer, "in"),
      CompositionRules.connect(serializer, "out", writer, "in"),
      CompositionRules.connect(writer, "out", reader, "in"),
      CompositionRules.connect(reader, "out", parser, "in"),
      CompositionRules.connect(parser, "out", expander, "in"),
      CompositionRules.connect(expander, "out", history, "in"),
      CompositionRules.connect(reader, "out", directParser, "in"),
      CompositionRules.connect(directParser, "out", history, "in"),
      CompositionRules.connect(
        lz4SimpleIntCompressor(4), "out",
        lz4SimpleIntDecompressor(4), "in"
      )
    )
    assert(edges.forall(_ == Right(())))

    assert(CompositionRules.connect(
      lzGreedyTokenizer(4), "out", adapter, "in"
    ).isLeft)
    assert(CompositionRules.connect(
      lz4BlockParser(32), "out", expander, "in"
    ).isLeft)
    assert(CompositionRules.connect(
      writer, "out", lz4BlockParser(64), "in"
    ).isLeft)
    assert(CompositionRules.connect(
      lz4BlockTokenParser(4), "out", history, "in"
    ).isLeft)
  }

  it should "type-check Snappy around shared LZ tokens and reject LZ4 bytes" in {
    import ImplementedModuleManifests._

    val tokenizer = lzGreedyTokenizer(8)
    val adapter = snappyTokenRecordAdapter(8, 64)
    val serializer = snappyRawSerializer(64)
    val writer = snappyContainerWriter
    val reader = snappyContainerReader
    val parser = snappyRawParser(64)
    val expander = snappyRecordTokenExpander(64, 8)
    val directParser = snappyRawTokenParser(8)
    val history = lzHistoryReplay(8)

    val edges = Seq(
      CompositionRules.connect(tokenizer, "out", adapter, "in"),
      CompositionRules.connect(adapter, "out", serializer, "in"),
      CompositionRules.connect(serializer, "out", writer, "in"),
      CompositionRules.connect(writer, "out", reader, "in"),
      CompositionRules.connect(reader, "out", parser, "in"),
      CompositionRules.connect(parser, "out", expander, "in"),
      CompositionRules.connect(reader, "out", directParser, "in"),
      CompositionRules.connect(directParser, "out", history, "in"),
      CompositionRules.connect(expander, "out", history, "in"),
      CompositionRules.connect(
        snappySimpleIntCompressor(4), "out",
        snappySimpleIntDecompressor(4), "in"
      )
    )
    assert(edges.forall(_ == Right(())))

    assert(CompositionRules.connect(
      lz4BlockSerializer(64), "out", writer, "in"
    ).isLeft)
    assert(CompositionRules.connect(
      snappyRawTokenParser(4), "out", history, "in"
    ).isLeft)
  }

}
