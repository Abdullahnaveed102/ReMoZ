/*
 * ReMoZ | manifest | MsbHuffmanNativeContractsSpec
 *
 * - Declare the exact explicit-codebook prefix encoder and decoder boundaries.
 * - Declare the addressed load provenance, physical records, and forward graph.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.protocol.{
  HuffmanCodebookEntryBeat,
  HuffmanCodebookLoadConfig
}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Native contract and typed-graph regression for the reusable MSB-first
  * Huffman/prefix-coding boundaries.
  */
class MsbHuffmanNativeContractsSpec extends AnyFlatSpec {
  behavior of "native MSB-first Huffman contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name")
    )

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name")
    )

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val frameConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )

  private val streamedFrameConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val frameMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val frameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

  it should "declare the exact explicit-codebook prefix encoder and decoder boundaries" in {
    val encoder = MsbHuffmanContracts.huffmanPrefixEncoder(
      symbolBits = 8,
      maxFrameSymbols = 64,
      maxCodeEntries = 16,
      maxCodeBits = 9,
      frameIdBits = 12,
      validateCodebook = true
    )
    val decoder = MsbHuffmanContracts.huffmanPrefixDecoder(
      symbolBits = 8,
      maxFrameSymbols = 64,
      maxCodeEntries = 16,
      maxCodeBits = 9,
      frameIdBits = 12
    )
    val codebook = record(
      MsbHuffmanContracts.huffmanCodebookSchema,
      "active-entry-layout" -> "active-prefix-inactive-zero",
      "code-alignment" -> "right-aligned",
      "code-length-bits" -> "4",
      "code-order" -> "msb-first",
      "codebook-language" -> "unique-symbol-prefix-free",
      "entry-count-bits" -> "5",
      "frame-id-bits" -> "12",
      "max-code-bits" -> "9",
      "max-code-entries" -> "16",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "8",
      "symbol-count-bits" -> "7"
    )
    val symbols = record(
      MsbHuffmanContracts.entropySymbolFrameSchema,
      "framing" -> "start-end-markers",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "8",
      "symbols-per-beat" -> "1"
    )
    val bits = record(
      MsbHuffmanContracts.entropyBitFrameSchema,
      "bit-order" -> "msb-first",
      "bits-per-beat" -> "1",
      "framing" -> "start-end-markers",
      "max-bits" -> "576"
    )

    assert(encoder.inputs.map(_.name) == Vector("codebook", "in"))
    assert(encoder.outputs.map(_.name) == Vector("out", "error"))
    assert(decoder.inputs.map(_.name) == Vector("codebook", "in"))
    assert(decoder.outputs.map(_.name) == Vector("out", "error"))

    assert(input(encoder, "codebook").payload == codebook)
    assert(input(decoder, "codebook").payload == codebook)
    assert(input(encoder, "in").payload == symbols)
    assert(output(encoder, "out").payload == bits)
    assert(input(decoder, "in").payload == bits)
    assert(output(decoder, "out").payload == symbols)
    assert(output(encoder, "error").payload == errorPayload)
    assert(output(decoder, "error").payload == errorPayload)

    assert(input(encoder, "codebook").semantics == frameConfiguration)
    assert(input(decoder, "codebook").semantics == frameConfiguration)
    assert(input(encoder, "in").semantics == frameData)
    assert(output(encoder, "out").semantics == frameData)
    assert(input(decoder, "in").semantics == frameData)
    assert(output(decoder, "out").semantics == frameData)
    assert(output(encoder, "error").semantics == frameError)
    assert(output(decoder, "error").semantics == frameError)

    Vector(encoder, decoder).foreach { contract =>
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
    }
    assert(encoder.maxOutputPerInput.contains(9))
    assert(decoder.maxOutputPerInput.contains(1))
    assert(encoder.inverse.contains(MsbHuffmanContracts.prefixDecoderIdentity))
    assert(decoder.inverse.contains(MsbHuffmanContracts.prefixEncoderIdentity))
    assert(parameters(encoder) == Map(
      "frame-id-bits" -> "12",
      "max-code-bits" -> "9",
      "max-code-entries" -> "16",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "8",
      "validate-codebook" -> "true"
    ))
    assert(parameters(decoder) == Map(
      "frame-id-bits" -> "12",
      "max-code-bits" -> "9",
      "max-code-entries" -> "16",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "8"
    ))
    assert(input(encoder, "codebook").description.contains(
      "frameId is captured but not compared or propagated"))
    assert(input(decoder, "codebook").description.contains(
      "frameId is captured but not compared or propagated"))
    assert(output(encoder, "error").description.contains(
      "emitted bits are not rolled back"))
    assert(output(decoder, "error").description.contains(
      "emitted symbols are not rolled back"))

    val trusted = MsbHuffmanContracts.huffmanPrefixEncoder(
      8, 64, 16, 9, frameIdBits = 12, validateCodebook = false)
    assert(input(trusted, "codebook").description.contains(
      "all legal-book checks are external"))
    assert(input(trusted, "codebook").description.contains(
      "frameId is not compared or propagated"))
    assert(parameters(trusted)("validate-codebook") == "false")
    assert(ModuleInstanceIdentity.requireForContract("validated", encoder)
      .parameterSet !=
      ModuleInstanceIdentity.requireForContract("trusted", trusted)
        .parameterSet)
  }

  it should "declare the addressed load provenance, physical records, and forward graph" in {
    val checked = MsbHuffmanContracts.huffmanPrefixEncoderAddressed(
      symbolBits = 7,
      maxFrameSymbols = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      frameIdBits = 12,
      validateCodebook = true
    )
    val trusted = MsbHuffmanContracts.huffmanPrefixEncoderAddressed(
      symbolBits = 7,
      maxFrameSymbols = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      frameIdBits = 12,
      validateCodebook = false
    )
    val cfg = record(
      MsbHuffmanContracts.huffmanCodebookLoadConfigSchema,
      "entry-count-bits" -> "7",
      "frame-id-bits" -> "12",
      "max-code-entries" -> "64",
      "max-frame-symbols" -> "64",
      "symbol-count-bits" -> "7"
    )
    val uncheckedEntry = record(
      MsbHuffmanContracts.huffmanCodebookEntryBeatSchema,
      "code-alignment" -> "right-aligned",
      "code-bits" -> "63",
      "code-length-bits" -> "6",
      "code-order" -> "msb-first",
      "entries-per-beat" -> "1",
      "entry-index-bits" -> "6",
      "framing" -> "start-end-markers",
      "max-code-bits" -> "63",
      "max-code-entries" -> "64",
      "symbol-bits" -> "7",
      "validation" -> MsbHuffmanContracts.uncheckedPrefixCandidate
    )
    val validatedEntry = uncheckedEntry.copy(
      parameters = uncheckedEntry.parameters.map { binding =>
        if (binding.name == "validation")
          RecordParameterBinding(
            binding.name,
            MsbHuffmanContracts.validatedPrefixFree
          )
        else binding
      }
    )
    val symbols = record(
      MsbHuffmanContracts.entropySymbolFrameSchema,
      "framing" -> "start-end-markers",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "7",
      "symbols-per-beat" -> "1"
    )
    val bits = record(
      MsbHuffmanContracts.entropyBitFrameSchema,
      "bit-order" -> "msb-first",
      "bits-per-beat" -> "1",
      "framing" -> "start-end-markers",
      "max-bits" -> "4032"
    )

    assert(checked.inputs.map(_.name) == Vector("cfg", "entry", "in"))
    assert(checked.outputs.map(_.name) == Vector("out", "error"))
    assert(input(checked, "cfg").payload == cfg)
    assert(input(checked, "entry").payload == uncheckedEntry)
    assert(input(trusted, "entry").payload == validatedEntry)
    assert(input(checked, "in").payload == symbols)
    assert(output(checked, "out").payload == bits)
    assert(output(checked, "error").payload == errorPayload)
    assert(input(checked, "cfg").semantics == frameConfiguration)
    assert(input(checked, "entry").semantics == streamedFrameConfiguration)
    assert(input(checked, "in").semantics == frameData)
    assert(output(checked, "out").semantics == frameData)
    assert(output(checked, "error").semantics == frameError)

    assert(checked.category == ModuleCategory.BitstreamEntropy)
    assert(checked.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(checked.stateScope == StateScope.Frame)
    assert(checked.stallBehavior == StallBehavior.InternallyReserved)
    assert(checked.correctness == CorrectnessClass.Exact)
    assert(checked.maxOutputPerInput.contains(63))
    assert(checked.inverse.isEmpty)
    assert(checked.reuseScope == ReuseScope.GenericPrimitive)
    assert(checked.legacy.isEmpty)
    assert(parameters(checked) == Map(
      "frame-id-bits" -> "12",
      "max-code-bits" -> "63",
      "max-code-entries" -> "64",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "7",
      "validate-codebook" -> "true"
    ))
    assert(parameters(trusted)("validate-codebook") == "false")
    assert(input(checked, "cfg").description.contains(
      "frameId is accepted but ignored"))
    assert(input(checked, "cfg").description.contains("2^symbolBits"))
    assert(input(checked, "entry").description.contains("prefix-freeness"))
    assert(input(trusted, "entry").description.contains(
      "skips only the prefix-free scan"))
    assert(output(checked, "error").description.contains(
      "discard a partial frame"))
    assert(output(checked, "error").description.contains(
      "full reload recovers"))

    assert(TypeCompatibility.payload(
      input(checked, "entry").payload,
      input(trusted, "entry").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      output(checked, "out").payload,
      output(trusted, "out").payload
    ) == TypeCompatibility.Direct)
    assert(ModuleInstanceIdentity.requireForContract("checked", checked)
      .parameterSet !=
      ModuleInstanceIdentity.requireForContract("trusted", trusted)
        .parameterSet)

    val rtlCfg = new HuffmanCodebookLoadConfig(64, 64, 12)
    assert(rtlCfg.frameId.getWidth == 12)
    assert(rtlCfg.symbolCount.getWidth == 7)
    assert(rtlCfg.entryCount.getWidth == 7)
    val rtlEntry = new HuffmanCodebookEntryBeat(7, 64, 63)
    assert(rtlEntry.index.getWidth == 6)
    assert(rtlEntry.entry.symbol.getWidth == 7)
    assert(rtlEntry.entry.code.getWidth == 63)
    assert(rtlEntry.entry.bitLength.getWidth == 6)
    assert(rtlEntry.frameStart.getWidth == 1)
    assert(rtlEntry.frameEnd.getWidth == 1)

    assert(CategoryContractPolicy.validate(checked).isEmpty)
    assert(CategoryContractPolicy.validate(trusted).isEmpty)
    assert(ModuleRegistry.build(Seq(RegistryEntry(checked))).isRight)
    assert(ModuleRegistry.build(Seq(RegistryEntry(trusted))).isRight)

    val graph = requireGraph(
      MsbHuffmanInstanceGraphs.addressedFramedPrefixPackSpine(
        symbolBits = 7,
        maxFrameSymbols = 64,
        maxCodeEntries = 64,
        maxCodeBits = 63,
        frameIdBits = 12,
        validateCodebook = false
      )
    )
    assert(graph.identity ==
      MsbHuffmanInstanceGraphs.addressedFramedPrefixPackSpineIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet == Set(
      "addressed-prefix-encoder", "framed-bit-to-byte"
    ))
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "addressed-prefix-encoder.out->framed-bit-to-byte.in"
    ))

    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(0, 64, 16, 9))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(9, 64, 16, 9))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(4, 64, 17, 9))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(
        8, Int.MaxValue, 16, 1))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(
        8, Int.MaxValue - 1, 16, 2))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(
        8, 1, 1, Int.MaxValue - 1))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(
        8, 64, 16, 9, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanCodebookEntryBeat(
        7, 64, 63, "unknown-provenance"))
    assertThrows[IllegalArgumentException](
      MsbHuffmanInstanceGraphs.addressedFramedPrefixPackSpine(
        8, Int.MaxValue - 1, 16, 2, 12, validateCodebook = true))
  }

  it should "declare reciprocal MSB bit-byte adapters without hiding padding or metadata" in {
    val bitToByte = MsbHuffmanContracts.msbEntropyBitToByte(
      maxBits = 576,
      frameIdBits = 12
    )
    val byteToBit = MsbHuffmanContracts.msbByteToEntropyBit(
      maxBits = 576,
      frameIdBits = 12
    )
    val cfg = record(
      MsbHuffmanContracts.entropyByteConfigSchema,
      "bit-count-bits" -> "10",
      "frame-id-bits" -> "12",
      "max-bits" -> "576"
    )
    val bits = record(
      MsbHuffmanContracts.entropyBitFrameSchema,
      "bit-order" -> "msb-first",
      "bits-per-beat" -> "1",
      "framing" -> "start-end-markers",
      "max-bits" -> "576"
    )
    val bytes = record(
      MsbHuffmanContracts.entropyByteFrameSchema,
      "bit-order" -> "msb-first",
      "byte-bits" -> "8",
      "bytes-per-beat" -> "1",
      "framing" -> "start-end-markers",
      "max-bytes" -> "72",
      "padding" -> "zero-low-bits"
    )
    val info = record(
      MsbHuffmanContracts.entropyByteFrameInfoSchema,
      "bit-count-bits" -> "10",
      "byte-count-bits" -> "7",
      "frame-id-bits" -> "12",
      "max-bits" -> "576",
      "max-bytes" -> "72"
    )

    assert(bitToByte.inputs.map(_.name) == Vector("cfg", "in"))
    assert(bitToByte.outputs.map(_.name) == Vector("out", "info", "error"))
    assert(byteToBit.inputs.map(_.name) == Vector("cfg", "in"))
    assert(byteToBit.outputs.map(_.name) == Vector("out", "error"))

    assert(input(bitToByte, "cfg").payload == cfg)
    assert(input(byteToBit, "cfg").payload == cfg)
    assert(input(bitToByte, "in").payload == bits)
    assert(output(bitToByte, "out").payload == bytes)
    assert(output(bitToByte, "info").payload == info)
    assert(input(byteToBit, "in").payload == bytes)
    assert(output(byteToBit, "out").payload == bits)

    assert(input(bitToByte, "cfg").semantics == frameConfiguration)
    assert(input(byteToBit, "cfg").semantics == frameConfiguration)
    assert(input(bitToByte, "in").semantics == frameData)
    assert(output(bitToByte, "out").semantics == frameData)
    assert(output(bitToByte, "info").semantics == frameMetadata)
    assert(input(byteToBit, "in").semantics == frameData)
    assert(output(byteToBit, "out").semantics == frameData)
    assert(output(bitToByte, "error").semantics == frameError)
    assert(output(byteToBit, "error").semantics == frameError)

    Vector(bitToByte, byteToBit).foreach { contract =>
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(parameters(contract) == Map(
        "frame-id-bits" -> "12",
        "max-bits" -> "576"
      ))
    }
    assert(bitToByte.maxOutputPerInput.contains(2))
    assert(byteToBit.maxOutputPerInput.contains(8))
    assert(bitToByte.inverse.contains(MsbHuffmanContracts.byteToBitIdentity))
    assert(byteToBit.inverse.contains(MsbHuffmanContracts.bitToByteIdentity))
    assert(input(bitToByte, "cfg").description.contains(
      "authoritative nonzero bitCount"))
    assert(input(byteToBit, "cfg").description.contains(
      "authoritative nonzero bitCount"))
    assert(input(bitToByte, "cfg").payload == input(byteToBit, "cfg").payload)
    assert(input(bitToByte, "in").description.contains(
      "matching the configured bitCount"))
    assert(input(byteToBit, "cfg").description.contains(
      "frameId is accepted but ignored"))
    assert(output(bitToByte, "out").description.contains("zero low-bit"))
    assert(input(byteToBit, "in").description.contains(
      "canonical zero low padding is a caller precondition"))
    assert(input(byteToBit, "in").description.contains(
      "ignored bits are not validated"))
    assert(output(byteToBit, "out").description.contains(
      "final-byte low padding is not exposed"))
    assert(output(bitToByte, "error").description.contains(
      "emitted complete bytes are not rolled back"))
    assert(output(byteToBit, "error").description.contains(
      "emitted bits are not rolled back"))
  }

  it should "declare the streamed-tree byte decoder and its external preconditions honestly" in {
    val decoder = MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
      symbolBits = 8,
      maxFrameSymbols = 64,
      maxNodes = 31,
      maxBytes = 72,
      frameIdBits = 12
    )
    val cfg = record(
      MsbHuffmanContracts.treeDecodeConfigSchema,
      "bit-count-bits" -> "10",
      "bit-count-policy" -> "zero-allows-byte-count-only",
      "byte-count-bits" -> "7",
      "frame-id-bits" -> "12",
      "max-bytes" -> "72",
      "max-frame-symbols" -> "64",
      "max-nodes" -> "31",
      "node-count-bits" -> "5",
      "symbol-count-bits" -> "7"
    )
    val nodes = record(
      MsbHuffmanContracts.treeNodeFrameSchema,
      "child-order" -> "forward-indices",
      "max-nodes" -> "31",
      "node-index-bits" -> "5",
      "node-order" -> "ordered-indices",
      "symbol-bits" -> "8",
      "tree-validity" -> "prevalidated-full-binary"
    )
    val bytes = record(
      MsbHuffmanContracts.entropyByteFrameSchema,
      "bit-order" -> "msb-first",
      "byte-bits" -> "8",
      "bytes-per-beat" -> "1",
      "framing" -> "start-end-markers",
      "max-bytes" -> "72",
      "padding" -> "zero-low-bits"
    )
    val symbols = record(
      MsbHuffmanContracts.entropySymbolFrameSchema,
      "framing" -> "start-end-markers",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "8",
      "symbols-per-beat" -> "1"
    )

    assert(decoder.inputs.map(_.name) == Vector("cfg", "node", "in"))
    assert(decoder.outputs.map(_.name) == Vector("out", "error"))
    assert(input(decoder, "cfg").payload == cfg)
    assert(input(decoder, "node").payload == nodes)
    assert(input(decoder, "in").payload == bytes)
    assert(output(decoder, "out").payload == symbols)
    assert(output(decoder, "error").payload == errorPayload)
    assert(input(decoder, "cfg").semantics == frameConfiguration)
    assert(input(decoder, "node").semantics == frameConfiguration)
    assert(input(decoder, "in").semantics == frameData)
    assert(output(decoder, "out").semantics == frameData)
    assert(output(decoder, "error").semantics == frameError)

    assert(decoder.category == ModuleCategory.BitstreamEntropy)
    assert(decoder.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(decoder.stateScope == StateScope.Frame)
    assert(decoder.stallBehavior == StallBehavior.InternallyReserved)
    assert(decoder.correctness == CorrectnessClass.Exact)
    assert(decoder.maxOutputPerInput.contains(8))
    assert(decoder.inverse.isEmpty)
    assert(decoder.reuseScope == ReuseScope.GenericPrimitive)
    assert(parameters(decoder) == Map(
      "frame-id-bits" -> "12",
      "max-bytes" -> "72",
      "max-frame-symbols" -> "64",
      "max-nodes" -> "31",
      "symbol-bits" -> "8"
    ))
    assert(!cfg.parameters.exists(_.name == "symbol-bits"))
    assert(input(decoder, "cfg").description.contains(
      "not propagated or compared"))
    assert(input(decoder, "in").description.contains("zero final padding"))
    assert(input(decoder, "node").description.contains("prevalidated tree"))
    assert(input(decoder, "node").description.contains("unique parents"))
    assert(input(decoder, "node").description.contains("reachability"))
    assert(output(decoder, "error").description.contains(
      "already accepted output symbols"))
    assert(output(decoder, "error").description.contains(
      "cfg plus tree reload"))

    val oneSymbol = MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
      8, maxFrameSymbols = 1, maxNodes = 1, maxBytes = 1, frameIdBits = 1)
    assert(oneSymbol.maxOutputPerInput.contains(1))
  }

  it should "satisfy category policy and close only the two truthful inverse pairs" in {
    val contracts = Vector(
      MsbHuffmanContracts.huffmanPrefixEncoder(8, 64, 16, 9, 12),
      MsbHuffmanContracts.huffmanPrefixDecoder(8, 64, 16, 9, 12),
      MsbHuffmanContracts.msbEntropyBitToByte(576, 12),
      MsbHuffmanContracts.msbByteToEntropyBit(576, 12),
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(8, 64, 31, 72, 12)
    )

    contracts.foreach { contract =>
      val issues = CategoryContractPolicy.validate(contract)
      assert(issues.isEmpty, s"${contract.identity}: $issues")
    }
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)

    val missingPrefixInverse = ModuleRegistry.build(Seq(
      RegistryEntry(contracts.head)
    ))
    assert(missingPrefixInverse.isLeft)
    assert(missingPrefixInverse.left.toOption.exists(_.exists(
      _.code == "missing-inverse"
    )))

    val missingAdapterInverse = ModuleRegistry.build(Seq(
      RegistryEntry(contracts(2))
    ))
    assert(missingAdapterInverse.isLeft)
    assert(missingAdapterInverse.left.toOption.exists(_.exists(
      _.code == "missing-inverse"
    )))
    assert(contracts.last.inverse.isEmpty)
  }

  it should "reject symbol, codebook, bit, byte, frame, and tree capacity substitutions" in {
    val mismatches = Vector(
      MsbHuffmanContracts.entropySymbolFrame(8, 64) ->
        MsbHuffmanContracts.entropySymbolFrame(9, 64),
      MsbHuffmanContracts.entropySymbolFrame(8, 64) ->
        MsbHuffmanContracts.entropySymbolFrame(8, 65),
      MsbHuffmanContracts.entropyBitFrame(576) ->
        MsbHuffmanContracts.entropyBitFrame(577),
      MsbHuffmanContracts.entropyByteFrame(72) ->
        MsbHuffmanContracts.entropyByteFrame(73),
      MsbHuffmanContracts.huffmanCodebook(8, 64, 16, 9, 12) ->
        MsbHuffmanContracts.huffmanCodebook(8, 64, 17, 9, 12),
      MsbHuffmanContracts.huffmanCodebook(8, 64, 16, 9, 12) ->
        MsbHuffmanContracts.huffmanCodebook(8, 64, 16, 10, 12),
      MsbHuffmanContracts.huffmanCodebook(8, 64, 16, 9, 12) ->
        MsbHuffmanContracts.huffmanCodebook(8, 64, 16, 9, 13),
      MsbHuffmanContracts.entropyByteConfig(576, 12) ->
        MsbHuffmanContracts.entropyByteConfig(576, 13),
      MsbHuffmanContracts.entropyByteFrameInfo(576, 12) ->
        MsbHuffmanContracts.entropyByteFrameInfo(577, 12),
      MsbHuffmanContracts.treeNodeFrame(8, 31) ->
        MsbHuffmanContracts.treeNodeFrame(8, 33),
      MsbHuffmanContracts.treeDecodeConfig(8, 64, 31, 72, 12) ->
        MsbHuffmanContracts.treeDecodeConfig(8, 64, 31, 73, 12)
    )

    mismatches.foreach { case (source, sink) =>
      val result = TypeCompatibility.payload(source, sink)
      assert(
        result.isInstanceOf[TypeCompatibility.Incompatible],
        s"expected an incompatible bounded record, got $result"
      )
    }
    assert(TypeCompatibility.payload(
      MsbHuffmanContracts.entropyBitFrame(576),
      MsbHuffmanContracts.entropyBitFrame(576)
    ) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      MsbHuffmanContracts.entropyByteFrame(72),
      MsbHuffmanContracts.entropyByteFrame(72)
    ) == TypeCompatibility.Direct)

    val nineBits = MsbHuffmanContracts.msbEntropyBitToByte(9, frameIdBits = 4)
    val sixteenBits =
      MsbHuffmanContracts.msbEntropyBitToByte(16, frameIdBits = 4)
    assert(TypeCompatibility.payload(
      output(nineBits, "out").payload,
      output(sixteenBits, "out").payload
    ) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      input(nineBits, "cfg").payload,
      input(sixteenBits, "cfg").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "build the fully native tree data spine and explicit-codebook byte round trip" in {
    val treeSpine = requireGraph(
      MsbHuffmanInstanceGraphs.msbTreeDataSpine(
        symbolBits = 8,
        maxFrameSymbols = 64,
        maxCodeEntries = 16,
        maxCodeBits = 9,
        frameIdBits = 12,
        validateCodebook = true
      )
    )
    val roundTrip = requireGraph(
      MsbHuffmanInstanceGraphs.explicitCodebookByteRoundTrip(
        symbolBits = 8,
        maxFrameSymbols = 64,
        maxCodeEntries = 16,
        maxCodeBits = 9,
        frameIdBits = 12,
        validateCodebook = true
      )
    )

    assert(treeSpine.identity.value ==
      "modularhwcomp.composition.msb-huffman-tree-data-spine")
    assert(treeSpine.nodeCount == 3)
    assert(treeSpine.edgeCount == 2)
    assert(treeSpine.nativeNodeCount == 3)
    assert(treeSpine.legacyNodeCount == 0)
    assert(treeSpine.isFullyNative)
    assert(treeSpine.registry.identities.map(_.instanceKey).toSet == Set(
      "prefix-encoder", "bit-to-byte", "tree-byte-decoder"
    ))
    assert(treeSpine.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "prefix-encoder.out->bit-to-byte.in",
      "bit-to-byte.out->tree-byte-decoder.in"
    ))

    assert(roundTrip.identity.value ==
      "modularhwcomp.composition.explicit-codebook-msb-byte-round-trip")
    assert(roundTrip.nodeCount == 4)
    assert(roundTrip.edgeCount == 3)
    assert(roundTrip.nativeNodeCount == 4)
    assert(roundTrip.legacyNodeCount == 0)
    assert(roundTrip.isFullyNative)
    assert(roundTrip.registry.identities.map(_.instanceKey).toSet == Set(
      "prefix-encoder", "bit-to-byte", "byte-to-bit", "prefix-decoder"
    ))
    assert(roundTrip.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "prefix-encoder.out->bit-to-byte.in",
      "bit-to-byte.out->byte-to-bit.in",
      "byte-to-bit.out->prefix-decoder.in"
    ))
  }

  it should "derive exact bounded capacities and reject invalid or overflowing parameters" in {
    assert(MsbHuffmanContracts.encodedBitCapacity(64, 9) == 576)
    assert(MsbHuffmanContracts.byteCapacity(576) == 72)
    assert(MsbHuffmanContracts.byteCapacity(577) == 73)
    assert(MsbHuffmanContracts.treeNodeCapacity(16) == 31)

    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.encodedBitCapacity(0, 1))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.encodedBitCapacity(1, 0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.encodedBitCapacity(Int.MaxValue, 2))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.byteCapacity(0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.treeNodeCapacity(0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.treeNodeCapacity(Int.MaxValue))

    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoder(0, 64, 16, 9))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoder(8, 0, 16, 9))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoder(8, 64, 0, 9))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoder(8, 64, 16, 0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoder(
        8, 64, 16, 9, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixDecoder(
        8, 64, 16, 9, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.msbEntropyBitToByte(0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.msbEntropyBitToByte(Int.MaxValue))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.msbEntropyBitToByte(1, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.msbByteToEntropyBit(0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.msbByteToEntropyBit(Int.MaxValue))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.msbByteToEntropyBit(1, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(0, 64, 31, 72))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(8, 0, 31, 72))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(8, 64, 0, 72))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(8, 64, 31, 0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
        8, 64, 31, 72, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
        8, 64, 31, Int.MaxValue))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.treeDecodeConfig(
        Int.MaxValue, 1, 1, 1, 1))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
        Int.MaxValue, 1, 1, 1, 1))
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoder(
        8, Int.MaxValue, 16, 2))
    assertThrows[IllegalArgumentException](
      MsbHuffmanInstanceGraphs.msbTreeDataSpine(
        8, Int.MaxValue, 16, 2, 12, validateCodebook = true))
  }
}
