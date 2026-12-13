/*
 * ReMoZ | manifest | ExactBlockBitPackingNativeGraphSpec
 *
 * - Declare six exact physical interfaces with distinct block meanings.
 * - Satisfy category policy and reciprocal inverse rules in normal mode.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class ExactBlockBitPackingNativeGraphSpec extends AnyFlatSpec {
  behavior of "native exact minimum-offset block contracts"

  private val UInt16 = ScalarFormat.UInt(16)
  private val SInt16 = ScalarFormat.SInt(16)

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(
      fail(s"${contract.identity} has no input named in")
    )

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(
      fail(s"${contract.identity} has no output named out")
    )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  private def parameterMap(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private def contracts(
      format: ScalarFormat,
      maxBlockSize: Int = 64
  ): Vector[ModuleContract] = Vector(
    ExactBlockBitPackingContracts.sequentialBlockMinMax(format, maxBlockSize),
    ExactBlockBitPackingContracts.bitWidthDetector(format, maxBlockSize),
    ExactBlockBitPackingContracts.blockOffsetEncoder(format, maxBlockSize),
    ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(format, maxBlockSize),
    ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
      format, maxBlockSize, leadingZeroLane = false),
    ExactBlockBitPackingContracts.blockOffsetDecoder(format, maxBlockSize)
  )

  it should "declare six exact physical interfaces with distinct block meanings" in {
    val modules = contracts(UInt16)
    val minMax = modules(0)
    val detector = modules(1)
    val encoder = modules(2)
    val packer = modules(3)
    val unpacker = modules(4)
    val decoder = modules(5)

    val minMaxPayload = ExactBlockBitPackingContracts.minMaxBlock(UInt16, 64)
    val analyzedPayload = ExactBlockBitPackingContracts.analyzedBlock(UInt16, 64)
    val offsetPayload = ExactBlockBitPackingContracts.offsetBlock(UInt16, 64)
    val packedPayload = ExactBlockBitPackingContracts.packedBlock(
      UInt16, 64, leadingZeroLane = false)

    assert(input(minMax).payload == PayloadType.Block(UInt16, 64))
    assert(output(minMax).payload == minMaxPayload)
    assert(input(detector).payload == minMaxPayload)
    assert(output(detector).payload == analyzedPayload)
    assert(input(encoder).payload == analyzedPayload)
    assert(output(encoder).payload == offsetPayload)
    assert(input(packer).payload == offsetPayload)
    assert(output(packer).payload == packedPayload)
    assert(input(unpacker).payload == packedPayload)
    assert(output(unpacker).payload == offsetPayload)
    assert(input(decoder).payload == offsetPayload)
    assert(output(decoder).payload == PayloadType.Block(UInt16, 64))

    assert(Seq(minMaxPayload, analyzedPayload, offsetPayload, packedPayload)
      .map(_.schemaIdentity).distinct.size == 4)
    assert(offsetPayload.parameters == Vector(
      RecordParameterBinding("base-meaning", "block-minimum"),
      RecordParameterBinding("code-meaning", "exact-minimum-offset"),
      RecordParameterBinding("source-format", "uint16")
    ))
    assert(packedPayload.parameters == Vector(
      RecordParameterBinding("base-meaning", "block-minimum"),
      RecordParameterBinding("bit-order", "lsb-first"),
      RecordParameterBinding("code-meaning", "exact-minimum-offset"),
      RecordParameterBinding("leading-zero-lane", "false"),
      RecordParameterBinding("source-format", "uint16")
    ))

    modules.foreach { contract =>
      assert(contract.inputs.map(_.name) == Vector("in"))
      assert(contract.outputs.map(_.name) == Vector("out"))
      assert(input(contract).semantics == output(contract).semantics)
      assert(input(contract).semantics == PortSemantics(
        PortRole.Data,
        TransferProtocol.ReadyValid,
        BoundarySemantics.Block,
        OrderingSemantics.InOrder
      ))
      assert(contract.interfaceProfile == InterfaceProfile.BlockTransform)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
      assert(contract.schema.revision == ContractSchema.moduleContract.revision)
      assert(contract.schema.capabilities.contains(
        ContractSchema.numericBlockRecordsCapability
      ))
    }
  }

  it should "satisfy category policy and reciprocal inverse rules in normal mode" in {
    val modules = contracts(UInt16)
    modules.foreach { contract =>
      val issues = CategoryContractPolicy.validate(contract)
      assert(issues.isEmpty, s"${contract.identity}: $issues")
    }

    val registry = ModuleRegistry.build(modules.map(RegistryEntry(_)))
    assert(registry.isRight)
    assert(modules(0).correctness == CorrectnessClass.Structural)
    assert(modules(1).correctness == CorrectnessClass.Structural)
    assert(modules.drop(2).forall(_.correctness == CorrectnessClass.Exact))
    assert(modules(2).inverse.contains(
      ExactBlockBitPackingContracts.blockOffsetDecoderIdentity))
    assert(modules(5).inverse.contains(
      ExactBlockBitPackingContracts.blockOffsetEncoderIdentity))
    assert(modules(3).inverse.contains(
      ExactBlockBitPackingContracts.serialUnpackerIdentity))
    assert(modules(4).inverse.contains(
      ExactBlockBitPackingContracts.serialPackerIdentity))

    val leadingZero =
      ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        UInt16, 64, leadingZeroLane = true)
    assert(leadingZero.inverse.isEmpty)
    assert(CategoryContractPolicy.validate(leadingZero).isEmpty)
  }

  it should "build the exact eight-node and seven-edge fully native UInt graph" in {
    val graph = requireGraph(
      ExactBlockBitPackingInstanceGraphs.roundTrip(UInt16, 64))

    assert(graph.nodeCount == 8)
    assert(graph.edgeCount == 7)
    assert(graph.nativeNodeCount == 8)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet == Set(
      "collector", "min-max", "bit-width", "offset-encoder", "packer",
      "unpacker", "offset-decoder", "expander"
    ))

    val declared = graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").toSet
    assert(declared == Set(
      "collector.out->min-max.in",
      "min-max.out->bit-width.in",
      "bit-width.out->offset-encoder.in",
      "offset-encoder.out->packer.in",
      "packer.out->unpacker.in",
      "unpacker.out->offset-decoder.in",
      "offset-decoder.out->expander.in"
    ))

    val entries = graph.registry.identities.flatMap(graph.registry.entry)
    assert(entries.forall(entry =>
      parameterMap(entry.contract).get("format").contains("uint16")))
    assert(entries.forall(entry =>
      parameterMap(entry.contract).get("max-block-size").contains("64")))
    val unpacker = entries.find(_.identity.instanceKey == "unpacker")
      .getOrElse(fail("missing unpacker"))
    assert(parameterMap(unpacker.contract)("leading-zero-lane") == "false")
  }

  it should "build a distinct fully native signed-integer graph" in {
    val graph = requireGraph(
      ExactBlockBitPackingInstanceGraphs.roundTrip(SInt16, 17))
    assert(graph.isFullyNative)
    assert(graph.nodeCount == 8)
    assert(graph.edgeCount == 7)

    val entries = graph.registry.identities.flatMap(graph.registry.entry)
    entries.foreach { entry =>
      assert(parameterMap(entry.contract)("format") == "sint16")
      assert(parameterMap(entry.contract)("max-block-size") == "17")
    }
    val encoder = entries.find(_.identity.instanceKey == "offset-encoder")
      .getOrElse(fail("missing signed offset encoder"))
    val encoded = output(encoder.contract).payload
      .asInstanceOf[PayloadType.NumericBlockRecord]
    assert(encoded.element == ScalarFormat.UInt(16))
    assert(encoded.parameters.contains(
      RecordParameterBinding("source-format", "sint16")))
  }

  it should "declare exact QSM, SZx, BDP, and BDN code profiles" in {
    val qsmPacker = ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(
      UInt16,
      64,
      codeMeaning =
        ExactBlockBitPackingContracts.zeroAnchorAbsoluteErrorIndexMeaning,
      baseMeaning = ExactBlockBitPackingContracts.zeroAnchorBaseMeaning
    )
    val qsmUnpacker = ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
      UInt16,
      64,
      codeMeaning =
        ExactBlockBitPackingContracts.zeroAnchorAbsoluteErrorIndexMeaning,
      baseMeaning = ExactBlockBitPackingContracts.zeroAnchorBaseMeaning
    )
    val szxUnpacker = ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
      UInt16,
      64,
      codeMeaning = ExactBlockBitPackingContracts.roundedStepIndexMeaning,
      baseMeaning = ExactBlockBitPackingContracts.blockMinimumBaseMeaning
    )
    val bdpUnpacker = ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
      UInt16,
      64,
      codeMeaning = ExactBlockBitPackingContracts.blockDeltaZigZagMeaning,
      baseMeaning = ExactBlockBitPackingContracts.blockAnchorBaseMeaning,
      codeBits = 17
    )
    val bdnUnpacker = ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
      UInt16,
      64,
      leadingZeroLane = true,
      codeMeaning = ExactBlockBitPackingContracts.blockDeltaZigZagMeaning,
      baseMeaning = ExactBlockBitPackingContracts.blockAnchorBaseMeaning,
      codeBits = 17
    )

    assert(TypeCompatibility.ports(
      output(qsmPacker), input(qsmUnpacker)) == TypeCompatibility.Direct)
    val qsmPayload = input(qsmUnpacker).payload
      .asInstanceOf[PayloadType.NumericBlockRecord]
    val szxPayload = input(szxUnpacker).payload
      .asInstanceOf[PayloadType.NumericBlockRecord]
    val bdpPayload = input(bdpUnpacker).payload
      .asInstanceOf[PayloadType.NumericBlockRecord]
    assert(qsmPayload.element == ScalarFormat.UInt(16))
    assert(bdpPayload.element == ScalarFormat.UInt(17))
    assert(qsmPayload.parameters.exists(binding =>
      binding.name == "code-meaning" &&
        binding.value == "zero-anchor-absolute-error-index"))
    assert(szxPayload.parameters.exists(binding =>
      binding.name == "code-meaning" && binding.value == "rounded-step-index"))
    assert(bdpPayload.parameters.exists(binding =>
      binding.name == "code-meaning" && binding.value == "block-delta-zigzag"))
    assert(TypeCompatibility.payload(qsmPayload, szxPayload)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(bdpUnpacker.inverse.contains(
      ExactBlockBitPackingContracts.serialPackerIdentity))
    assert(parameterMap(bdpUnpacker)("code-bits") == "17")
    assert(parameterMap(bdpUnpacker)("leading-zero-lane") == "false")
    assert(bdnUnpacker.inverse.isEmpty)
    assert(parameterMap(bdnUnpacker)("leading-zero-lane") == "true")
  }

  it should "reject floating formats and invalid constructor bounds" in {
    val floatingFactories: Vector[() => ModuleContract] = Vector(
      () => ExactBlockBitPackingContracts.sequentialBlockMinMax(
        ScalarFormat.binary16, 64),
      () => ExactBlockBitPackingContracts.bitWidthDetector(
        ScalarFormat.binary16, 64),
      () => ExactBlockBitPackingContracts.blockOffsetEncoder(
        ScalarFormat.binary16, 64),
      () => ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(
        ScalarFormat.binary16, 64),
      () => ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        ScalarFormat.binary16, 64),
      () => ExactBlockBitPackingContracts.blockOffsetDecoder(
        ScalarFormat.binary16, 64)
    )
    floatingFactories.foreach(factory =>
      assertThrows[IllegalArgumentException](factory()))
    assertThrows[IllegalArgumentException] {
      ExactBlockBitPackingInstanceGraphs.roundTrip(ScalarFormat.binary32, 64)
    }

    val invalidBounds: Vector[() => ModuleContract] = Vector(
      () => ExactBlockBitPackingContracts.sequentialBlockMinMax(UInt16, 0),
      () => ExactBlockBitPackingContracts.bitWidthDetector(UInt16, 0),
      () => ExactBlockBitPackingContracts.blockOffsetEncoder(UInt16, 0),
      () => ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(UInt16, 0),
      () => ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(UInt16, 0),
      () => ExactBlockBitPackingContracts.blockOffsetDecoder(UInt16, 0)
    )
    invalidBounds.foreach(factory =>
      assertThrows[IllegalArgumentException](factory()))
    assertThrows[IllegalArgumentException] {
      ExactBlockBitPackingContracts.sequentialBlockMinMax(null, 64)
    }
  }

  it should "reject capacity, integer-format, and record-meaning mismatches" in {
    val capacity = TypeCompatibility.payload(
      ExactBlockBitPackingContracts.offsetBlock(UInt16, 64),
      ExactBlockBitPackingContracts.offsetBlock(UInt16, 32)
    )
    assert(capacity.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(capacity.toString.contains("block-size adapter"))

    val integerFormat = TypeCompatibility.payload(
      ExactBlockBitPackingContracts.offsetBlock(UInt16, 64),
      ExactBlockBitPackingContracts.offsetBlock(SInt16, 64)
    )
    assert(integerFormat.isInstanceOf[TypeCompatibility.Incompatible])
    assert(integerFormat.toString.contains("source-format"))

    val exactOffset = ExactBlockBitPackingContracts.offsetBlock(UInt16, 64)
    val quantizedOffset = exactOffset.copy(parameters = Vector(
      RecordParameterBinding("code-meaning", "quantization-index")
    ))
    val meaning = TypeCompatibility.payload(exactOffset, quantizedOffset)
    assert(meaning.isInstanceOf[TypeCompatibility.Incompatible])
    assert(meaning.toString.contains("parameter mismatch"))
  }

  it should "reject bit-order and leading-zero-lane payload mismatches" in {
    val ordinary = ExactBlockBitPackingContracts.packedBlock(
      UInt16, 64, leadingZeroLane = false)
    val implicitZero = ExactBlockBitPackingContracts.packedBlock(
      UInt16, 64, leadingZeroLane = true)
    val leading = TypeCompatibility.payload(ordinary, implicitZero)
    assert(leading.isInstanceOf[TypeCompatibility.Incompatible])
    assert(leading.toString.contains("leading-zero-lane"))

    val msbFirst = ordinary.copy(parameters = Vector(
      RecordParameterBinding("base-meaning", "block-minimum"),
      RecordParameterBinding("bit-order", "msb-first"),
      RecordParameterBinding("code-meaning", "exact-minimum-offset"),
      RecordParameterBinding("leading-zero-lane", "false"),
      RecordParameterBinding("source-format", "uint16")
    ))
    val order = TypeCompatibility.payload(ordinary, msbFirst)
    assert(order.isInstanceOf[TypeCompatibility.Incompatible])
    assert(order.toString.contains("bit-order"))

    val packer = entry(
      "packer",
      ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(UInt16, 64))
    val unpacker = entry(
      "unpacker",
      ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        UInt16, 64, leadingZeroLane = true))
    val graph = ModuleInstanceGraph.build(
      ExactBlockBitPackingInstanceGraphs.graphIdentity,
      Seq(packer, unpacker),
      Seq(ModuleInstanceEdge(packer.identity, "out", unpacker.identity, "in"))
    )
    assert(graph.isLeft)
    assert(graph.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" &&
        issue.message.contains("leading-zero-lane")
    )))
  }

  it should "reject false instance parameter labels" in {
    val contract =
      ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        UInt16, 64, leadingZeroLane = false)
    val mislabeledParameters = ParameterSetIdentity.from(Map(
      "base-meaning" -> "block-minimum",
      "code-bits" -> "16",
      "code-meaning" -> "exact-minimum-offset",
      "format" -> "uint16",
      "leading-zero-lane" -> "true",
      "max-block-size" -> "64"
    )).fold(message => fail(message), identity)
    val mislabeled = ModuleInstanceIdentity.requireValid(
      "unpacker",
      contract.identity,
      mislabeledParameters
    )
    val result = ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(mislabeled, contract)
    ))

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(issue =>
      issue.code == "instance-parameter-set-mismatch" &&
        issue.message.contains("leading-zero-lane=false")
    )))
  }
}
