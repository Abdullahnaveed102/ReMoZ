/*
 * ReMoZ | manifest | BlockDeltaZigZagNativeContractsSpec
 *
 * - Derive exact UInt and SInt block and code-record shapes.
 * - Lock physical ports, block policy, and registry-safe inverse metadata.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks native types and truthful forward-only graphs for the block codec pair. */
class BlockDeltaZigZagNativeContractsSpec extends AnyFlatSpec {
  behavior of "native block delta ZigZag contracts"

  private val UInt16 = ScalarFormat.UInt(16)
  private val SInt16 = ScalarFormat.SInt(16)

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(contract.identity.toString + " has no input named " + name))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(contract.identity.toString + " has no output named " + name))

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      issue.code + ": " + issue.message).mkString("; ")),
    identity
  )

  private def graphEntries(
      graph: ModuleInstanceGraph
  ): Map[String, ModuleInstanceEntry] =
    graph.registry.identities.flatMap(graph.registry.entry)
      .map(item => item.identity.instanceKey -> item).toMap

  it should "derive exact UInt and SInt block and code-record shapes" in {
    Vector[ScalarFormat.IntegerFormat](UInt16, SInt16).foreach { format =>
      val encoder = BlockDeltaZigZagContracts.encoder(format, 64)
      val decoder = BlockDeltaZigZagContracts.decoder(format, 64)
      val code = ExactBlockBitPackingContracts.codeBlock(
        format,
        17,
        64,
        ExactBlockBitPackingContracts.blockDeltaZigZagMeaning,
        ExactBlockBitPackingContracts.blockAnchorBaseMeaning
      )

      assert(BlockDeltaZigZagContracts.codeBlock(format, 64) == code)
      assert(input(encoder, "in").payload == PayloadType.Block(format, 64))
      assert(output(encoder, "out").payload == code)
      assert(input(decoder, "in").payload == code)
      assert(output(decoder, "out").payload == PayloadType.Block(format, 64))
      assert(code.element == ScalarFormat.UInt(17))
      assert(code.parameters == Vector(
        RecordParameterBinding("base-meaning", "block-anchor"),
        RecordParameterBinding("code-meaning", "block-delta-zigzag"),
        RecordParameterBinding("source-format", format.canonicalName)
      ))
      assert(parameters(encoder) == Map(
        "format" -> format.canonicalName,
        "max-block-size" -> "64"
      ))
      assert(parameters(decoder) == parameters(encoder))
      assert(ScalarFormat.signedData(format) == (format == SInt16))
    }
  }

  it should "lock physical ports, block policy, and registry-safe inverse metadata" in {
    val encoder = BlockDeltaZigZagContracts.encoder(UInt16, 64)
    val decoder = BlockDeltaZigZagContracts.decoder(UInt16, 64)
    val blockSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Block,
      OrderingSemantics.InOrder
    )

    assert(encoder.inputs.map(_.name) == Vector("in"))
    assert(encoder.outputs.map(_.name) == Vector("out"))
    assert(decoder.inputs.map(_.name) == Vector("in"))
    assert(decoder.outputs.map(_.name) == Vector("out", "error"))

    Seq(encoder, decoder).foreach { contract =>
      assert(contract.category == ModuleCategory.PredictionStatistics)
      assert(contract.interfaceProfile == InterfaceProfile.BlockTransform)
      assert(contract.stateScope == StateScope.Block)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
      assert(input(contract, "in").semantics == blockSemantics)
      assert(output(contract, "out").semantics == blockSemantics)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        contract.identity.toString + ": " + CategoryContractPolicy.validate(contract))
    }

    val error = output(decoder, "error")
    assert(error.payload ==
      PayloadType.Record("modularhwcomp.record.stream-status"))
    assert(error.semantics == PortSemantics(
      PortRole.Status,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Block,
      OrderingSemantics.InOrder
    ))

    // Decoder acceptance is deliberately broader than encoder canonical form.
    // Neither module claims an unconditional record-identity inverse; the
    // canonical source-block guarantee is represented by the graphs below.
    assert(encoder.inverse.isEmpty)
    assert(decoder.inverse.isEmpty)
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(encoder),
      RegistryEntry(decoder)
    )).isRight)
  }

  it should "state asserted preconditions, canonicalization, timing, and errors" in {
    val encoder = BlockDeltaZigZagContracts.encoder(SInt16, 64)
    val decoder = BlockDeltaZigZagContracts.decoder(SInt16, 64)
    val encoderIn = input(encoder, "in").description
    val encoderOut = output(encoder, "out").description
    val decoderIn = input(decoder, "in").description
    val decoderOut = output(decoder, "out").description
    val error = output(decoder, "error").description

    assert(encoderIn.contains(
      "itemCount in [1,maxBlockSize] is an asserted caller precondition"))
    assert(encoderOut.contains("offset lane zero is zero"))
    assert(encoderOut.contains("minimal OR-derived active-code width"))
    assert(encoderOut.contains("inactive code lanes are canonical zero"))
    assert(encoderOut.contains("input tag is unchanged"))
    assert(encoderOut.contains("itemCount + 1 cycles"))
    assert(encoderOut.contains(
      "output retirement cannot accept a new block on the same edge"))

    assert(decoderIn.contains(
      "itemCount in [1,maxBlockSize] and bitWidth <= codeBits (17)"))
    assert(decoderIn.contains("active codes above the declared bitWidth"))
    assert(decoderIn.contains("inactive code lanes are accepted"))
    assert(decoderIn.contains("not a canonical reverse domain"))
    assert(decoderOut.contains("inactive sample lanes canonical zero"))
    assert(decoderOut.contains("input tag unchanged"))
    assert(decoderOut.contains("itemCount + 1 cycles"))
    assert(decoderOut.contains(
      "output retirement cannot accept a new block on the same edge"))

    assert(error.contains("unbackpressured one-cycle MalformedStream"))
    assert(error.contains("nonzero high base bit"))
    assert(error.contains("nonzero offset lane zero"))
    assert(error.contains("outside the declared UInt or SInt range"))
    assert(error.contains("failure is atomic and publishes no output block"))
    assert(error.contains("new input may be accepted during the pulse"))
    assert(error.contains("adjacent failure that keeps valid high"))
    assert(error.contains(
      "itemCount and bitWidth violations are caller errors"))
  }

  it should "reject format, width, capacity, and record-meaning substitutions" in {
    val uintCode = BlockDeltaZigZagContracts.codeBlock(UInt16, 64)
    val signedCode = BlockDeltaZigZagContracts.codeBlock(SInt16, 64)
    val narrowCode = BlockDeltaZigZagContracts.codeBlock(
      ScalarFormat.UInt(8), 64)
    val smallerBlock = BlockDeltaZigZagContracts.codeBlock(UInt16, 32)
    val otherMeaning = ExactBlockBitPackingContracts.codeBlock(
      UInt16,
      17,
      64,
      "absolute-value-zigzag",
      ExactBlockBitPackingContracts.blockAnchorBaseMeaning
    )

    val signedness = TypeCompatibility.payload(uintCode, signedCode)
    val width = TypeCompatibility.payload(uintCode, narrowCode)
    val capacity = TypeCompatibility.payload(uintCode, smallerBlock)
    val meaning = TypeCompatibility.payload(uintCode, otherMeaning)

    assert(signedness.isInstanceOf[TypeCompatibility.Incompatible])
    assert(signedness.toString.contains("source-format"))
    assert(width.isInstanceOf[TypeCompatibility.Incompatible])
    assert(width.toString.contains("source-format"))
    assert(capacity.isInstanceOf[
      TypeCompatibility.ExplicitAdapterRequired])
    assert(capacity.toString.contains("block-size adapter"))
    assert(meaning.isInstanceOf[TypeCompatibility.Incompatible])
    assert(meaning.toString.contains("parameter mismatch"))

    assert(TypeCompatibility.ports(
      output(BlockDeltaZigZagContracts.encoder(UInt16, 64), "out"),
      input(BlockDeltaZigZagContracts.decoder(SInt16, 64), "in")
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "build only the canonical two-node forward data round trip" in {
    Vector[ScalarFormat.IntegerFormat](UInt16, SInt16).foreach { format =>
      val graph = requireGraph(
        BlockDeltaZigZagInstanceGraphs.roundTrip(format, 64))
      val entries = graphEntries(graph)

      assert(graph.identity ==
        BlockDeltaZigZagInstanceGraphs.roundTripIdentity)
      assert(graph.nodeCount == 2)
      assert(graph.edgeCount == 1)
      assert(graph.nativeNodeCount == 2)
      assert(graph.isFullyNative)
      assert(entries.keySet == Set("encoder", "decoder"))
      assert(graph.edges.map(edge =>
        edge.producer.instanceKey + "." + edge.outputName + "->" +
          edge.consumer.instanceKey + "." + edge.inputName) ==
        Vector("encoder.out->decoder.in"))
      assert(graph.edges.forall(edge =>
        edge.outputName == "out" && edge.inputName == "in"))
      assert(!graph.edges.exists(_.producer.instanceKey == "decoder"))
      assert(output(entries("decoder").contract, "error").semantics.role ==
        PortRole.Status)
    }
  }

  it should "build the exact four-node all-lanes packed forward graph" in {
    val graph = requireGraph(
      BlockDeltaZigZagInstanceGraphs.packedRoundTrip(SInt16, 64))
    val entries = graphEntries(graph)
    val meaning = ExactBlockBitPackingContracts.blockDeltaZigZagMeaning
    val base = ExactBlockBitPackingContracts.blockAnchorBaseMeaning
    val code = BlockDeltaZigZagContracts.codeBlock(SInt16, 64)
    val packed = ExactBlockBitPackingContracts.packedCodeBlock(
      SInt16,
      17,
      64,
      leadingZeroLane = false,
      codeMeaning = meaning,
      baseMeaning = base
    )

    assert(graph.identity ==
      BlockDeltaZigZagInstanceGraphs.packedRoundTripIdentity)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 3)
    assert(graph.nativeNodeCount == 4)
    assert(graph.isFullyNative)
    assert(entries.keySet == Set("encoder", "packer", "unpacker", "decoder"))
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName) == Vector(
      "encoder.out->packer.in",
      "packer.out->unpacker.in",
      "unpacker.out->decoder.in"
    ))

    assert(output(entries("encoder").contract, "out").payload == code)
    assert(input(entries("packer").contract, "in").payload == code)
    assert(output(entries("packer").contract, "out").payload == packed)
    assert(input(entries("unpacker").contract, "in").payload == packed)
    assert(output(entries("unpacker").contract, "out").payload == code)
    assert(input(entries("decoder").contract, "in").payload == code)
    assert(parameters(entries("unpacker").contract)(
      "leading-zero-lane") == "false")
    assert(parameters(entries("packer").contract)("code-bits") == "17")
    assert(!graph.edges.exists(edge =>
      edge.outputName == "error" ||
        edge.producer.instanceKey == "decoder"))
  }

  it should "reject illegal elaborations and implicit anchor-lane omission" in {
    val unsupportedFormats: Vector[ScalarFormat] = Vector(
      ScalarFormat.binary16,
      ScalarFormat.BFloat16,
      ScalarFormat.Fixed(16, 8, signed = true),
      ScalarFormat.Opaque(16, "example.format.block-sample")
    )
    unsupportedFormats.foreach { format =>
      assertThrows[IllegalArgumentException](
        BlockDeltaZigZagContracts.encoder(format, 64))
      assertThrows[IllegalArgumentException](
        BlockDeltaZigZagContracts.decoder(format, 64))
      assertThrows[IllegalArgumentException](
        BlockDeltaZigZagContracts.codeBlock(format, 64))
      assertThrows[IllegalArgumentException](
        BlockDeltaZigZagInstanceGraphs.roundTrip(format, 64))
      assertThrows[IllegalArgumentException](
        BlockDeltaZigZagInstanceGraphs.packedRoundTrip(format, 64))
    }

    Seq(0, -1).foreach { maxBlockSize =>
      assertThrows[IllegalArgumentException](
        BlockDeltaZigZagContracts.encoder(UInt16, maxBlockSize))
      assertThrows[IllegalArgumentException](
        BlockDeltaZigZagContracts.decoder(UInt16, maxBlockSize))
      assertThrows[IllegalArgumentException](
        BlockDeltaZigZagInstanceGraphs.roundTrip(UInt16, maxBlockSize))
      assertThrows[IllegalArgumentException](
        BlockDeltaZigZagInstanceGraphs.packedRoundTrip(UInt16, maxBlockSize))
    }
    assertThrows[IllegalArgumentException](
      BlockDeltaZigZagContracts.encoder(ScalarFormat.UInt(1), 64))
    assertThrows[IllegalArgumentException](
      BlockDeltaZigZagContracts.decoder(ScalarFormat.UInt(1), 64))
    assertThrows[IllegalArgumentException](
      BlockDeltaZigZagContracts.encoder(null, 64))
    assertThrows[IllegalArgumentException](
      BlockDeltaZigZagInstanceGraphs.packedRoundTrip(null, 64))

    val ordinary = ExactBlockBitPackingContracts.packedCodeBlock(
      UInt16,
      17,
      64,
      leadingZeroLane = false,
      codeMeaning =
        ExactBlockBitPackingContracts.blockDeltaZigZagMeaning,
      baseMeaning =
        ExactBlockBitPackingContracts.blockAnchorBaseMeaning
    )
    val omittedAnchor = ExactBlockBitPackingContracts.packedCodeBlock(
      UInt16,
      17,
      64,
      leadingZeroLane = true,
      codeMeaning =
        ExactBlockBitPackingContracts.blockDeltaZigZagMeaning,
      baseMeaning =
        ExactBlockBitPackingContracts.blockAnchorBaseMeaning
    )
    val compatibility =
      TypeCompatibility.payload(ordinary, omittedAnchor)
    assert(compatibility.isInstanceOf[TypeCompatibility.Incompatible])
    assert(compatibility.toString.contains("leading-zero-lane"))
  }
}
