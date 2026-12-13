/*
 * ReMoZ | manifest | LsbWordByteNativeContractsSpec
 *
 * - Declare the exact fixed-64 word and formatted scalar-byte schemas.
 * - Lock ports, protocol semantics, state, stalls, bounds, and policy.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Locks the fixed 64-bit LSB-word/scalar-byte storage boundary.
  *
  * Direct type compatibility here means that physical storage bytes can be
  * wired without an adapter. It does not mean that a partial terminal
  * LsbBitWord record survives word -> bytes -> word unchanged: the parser
  * intentionally emits validBits=64 and the parent format owns logical length.
  */
class LsbWordByteNativeContractsSpec extends AnyFlatSpec {
  behavior of "native fixed LSB-word/scalar-byte contracts"

  private def input(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.inputs.find(_.name == name).getOrElse(
    fail(s"${contract.identity} has no input named $name"))

  private def output(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.outputs.find(_.name == name).getOrElse(
    fail(s"${contract.identity} has no output named $name"))

  private def recordParameters(payload: PayloadType): Map[String, String] =
    payload.asInstanceOf[PayloadType.Record].parameters.map(binding =>
      binding.name -> binding.value).toMap

  private def contractParameters(
      contract: ModuleContract
  ): Map[String, String] = contract.elaborationParameters.map(binding =>
    binding.name -> binding.value).toMap

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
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

  private def graphEntries(
      graph: ModuleInstanceGraph
  ): Map[String, ModuleInstanceEntry] =
    graph.registry.identities.flatMap(graph.registry.entry)
      .map(item => item.identity.instanceKey -> item).toMap

  it should "declare the exact fixed-64 word and formatted scalar-byte schemas" in {
    val wordToByte = LsbWordByteContracts.wordToByte
    val byteToWord = LsbWordByteContracts.byteToWord
    val word = LsbReservoirContracts.bitWord(64)
    val bytes = PayloadType.Bytes(
      1,
      Some(LsbWordByteContracts.storageByteFormatIdentity)
    )

    assert(input(wordToByte, "in").payload == word)
    assert(output(wordToByte, "out").payload == bytes)
    assert(input(byteToWord, "in").payload == bytes)
    assert(output(byteToWord, "out").payload == word)
    assert(LsbWordByteContracts.storageBytes == bytes)

    assert(word.asInstanceOf[PayloadType.Record].schemaIdentity ==
      LsbReservoirContracts.bitWordSchema)
    assert(recordParameters(word) == Map(
      "bit-order" -> "lsb-first",
      "data-bits" -> "64",
      "frame-end-bits" -> "1",
      "frame-start-bits" -> "1",
      "framing" -> "start-end-markers",
      "nonfinal-count-rule" -> "full-word",
      "terminal-count-rule" -> "one-through-word",
      "terminal-padding" -> "zero-high-bits",
      "valid-count-bits" -> "7",
      "word-bits" -> "64",
      "zero-length-frame" -> "unsupported"
    ))

    assert(TypeCompatibility.ports(
      output(wordToByte, "out"), input(byteToWord, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(bytes, PayloadType.Bytes(1, None))
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      word, LsbReservoirContracts.bitWord(8))
      .isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "lock ports, protocol semantics, state, stalls, bounds, and policy" in {
    val wordToByte = LsbWordByteContracts.wordToByte
    val byteToWord = LsbWordByteContracts.byteToWord
    val contracts = Vector(wordToByte, byteToWord)

    assert(wordToByte.inputs.map(_.name) == Vector("in"))
    assert(wordToByte.outputs.map(_.name) == Vector("out", "error"))
    assert(byteToWord.inputs.map(_.name) == Vector("in"))
    assert(byteToWord.outputs.map(_.name) == Vector("out", "error"))

    contracts.foreach { contract =>
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
      assert(contractParameters(contract).isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}")

      val dataPorts = Vector(input(contract, "in"), output(contract, "out"))
      dataPorts.foreach { port =>
        assert(port.semantics.role == PortRole.Data)
        assert(port.semantics.transfer == TransferProtocol.ReadyValid)
        assert(port.semantics.boundary == BoundarySemantics.Frame)
        assert(port.semantics.ordering == OrderingSemantics.InOrder)
        assert(!port.semantics.optional)
      }

      val error = output(contract, "error")
      assert(error.payload == PayloadType.Record(
        "modularhwcomp.record.stream-status"))
      assert(error.semantics.role == PortRole.Status)
      assert(error.semantics.transfer == TransferProtocol.ValidPulse)
      assert(error.semantics.boundary == BoundarySemantics.Frame)
      assert(error.semantics.ordering == OrderingSemantics.InOrder)
      assert(!error.semantics.optional)
    }

    assert(wordToByte.maxOutputPerInput.contains(8))
    assert(byteToWord.maxOutputPerInput.contains(1))
    assert(wordToByte.inverse.contains(LsbWordByteContracts.byteToWordIdentity))
    assert(byteToWord.inverse.contains(LsbWordByteContracts.wordToByteIdentity))
  }

  it should "state the complete validation, framing, and recovery behavior" in {
    val serializer = LsbWordByteContracts.wordToByte
    val parser = LsbWordByteContracts.byteToWord
    val serializerInput = input(serializer, "in").description.toLowerCase
    val serializerOutput = output(serializer, "out").description.toLowerCase
    val serializerError = output(serializer, "error").description.toLowerCase
    val parserInput = input(parser, "in").description.toLowerCase
    val parserOutput = output(parser, "out").description.toLowerCase
    val parserError = output(parser, "error").description.toLowerCase

    assert(serializerInput.contains("nonempty"))
    assert(serializerInput.contains("only a terminal word"))
    assert(serializerInput.contains("unused high bits must be zero"))
    assert(serializerInput.contains("framestart"))
    assert(serializerOutput.contains("exactly eight scalar bytes"))
    assert(serializerOutput.contains("least-significant byte first"))
    assert(serializerOutput.contains("zero high padding"))
    assert(serializerOutput.contains("byte zero"))
    assert(serializerOutput.contains("byte seven"))
    assert(serializerError.contains("next-cycle one-shot"))
    assert(serializerError.contains("without retracting prior bytes"))
    assert(serializerError.contains("fresh frame"))

    assert(parserInput.contains("nbytes exactly one"))
    assert(parserInput.contains("frameend only on byte seven"))
    assert(parserInput.contains("multiple of eight"))
    assert(parserInput.contains("no timeout"))
    assert(parserOutput.contains("little-endian"))
    assert(parserOutput.contains("validbits equal to 64"))
    assert(parserOutput.contains("external schedule"))
    assert(parserError.contains("next-cycle one-shot"))
    assert(parserError.contains("partial group is discarded"))
    assert(parserError.contains("prior complete words remain visible"))
    assert(parserError.contains("fresh frame"))
  }

  it should "make the conditional inverse and terminal normalization explicit" in {
    val serializer = LsbWordByteContracts.wordToByte
    val parser = LsbWordByteContracts.byteToWord
    val sourceWord = input(serializer, "in")
    val reconstructedWord = output(parser, "out")
    val storedBytes = output(serializer, "out")

    assert(serializer.inverse.contains(parser.identity))
    assert(parser.inverse.contains(serializer.identity))
    assert(sourceWord.payload == reconstructedWord.payload)
    assert(recordParameters(sourceWord.payload)("terminal-count-rule") ==
      "one-through-word")
    assert(storedBytes.description.toLowerCase.contains(
      "partial terminal logical word"))
    assert(storedBytes.description.toLowerCase.contains("physically expanded"))
    assert(reconstructedWord.description.toLowerCase.contains(
      "always with validbits equal to 64"))
    assert(reconstructedWord.description.toLowerCase.contains(
      "partial terminal logical count requires an external schedule"))

    // No data port carries the erased terminal count alongside the bytes.
    assert(storedBytes.payload == LsbWordByteContracts.storageBytes)
    assert(!serializer.ports.exists(_.name.toLowerCase.contains("length")))
    assert(!parser.ports.exists(_.name.toLowerCase.contains("length")))
    assert(!parser.ports.exists(_.name.toLowerCase.contains("header")))
  }

  it should "give each parameterless instance the canonical none identity" in {
    val serializerA = entry("serializer-a", LsbWordByteContracts.wordToByte)
    val serializerB = entry("serializer-b", LsbWordByteContracts.wordToByte)
    val parser = entry("parser", LsbWordByteContracts.byteToWord)

    Vector(serializerA, serializerB, parser).foreach { item =>
      assert(item.identity.parameterSet.value == "none")
      assert(item.identity.parameterSet.bindings.isEmpty)
      assert(item.contract.elaborationParameters.isEmpty)
    }
    assert(serializerA.identity.module == serializerB.identity.module)
    assert(serializerA.identity != serializerB.identity)
    assert(serializerA.identity.parameterSet == serializerB.identity.parameterSet)
    assert(serializerA.identity.module != parser.identity.module)
  }

  it should "build the native two-node physical normalization graph" in {
    val graph = requireGraph(
      LsbWordByteInstanceGraphs.storageNormalizationPath)
    val entries = graphEntries(graph)

    assert(graph.identity ==
      LsbWordByteInstanceGraphs.storageNormalizationIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(entries.keySet == Set("word-to-byte", "byte-to-word"))
    assert(entries("word-to-byte").contract == LsbWordByteContracts.wordToByte)
    assert(entries("byte-to-word").contract == LsbWordByteContracts.byteToWord)

    val edge = graph.edges.head
    assert(edge.producer.instanceKey == "word-to-byte")
    assert(edge.outputName == "out")
    assert(edge.consumer.instanceKey == "byte-to-word")
    assert(edge.inputName == "in")
    assert(TypeCompatibility.ports(
      output(entries("word-to-byte").contract, edge.outputName),
      input(entries("byte-to-word").contract, edge.inputName)
    ) == TypeCompatibility.Direct)
  }

  it should "build the four-node stored-bit spine with external scheduling" in {
    val graph = requireGraph(
      LsbWordByteInstanceGraphs.scheduledStoredBitPath(136, 64))
    val entries = graphEntries(graph)

    assert(graph.identity ==
      LsbWordByteInstanceGraphs.scheduledStoredBitPathIdentity)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 3)
    assert(graph.nativeNodeCount == 4)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(entries.keySet == Set(
      "reservoir-writer", "word-to-byte", "byte-to-word", "reservoir-reader"))
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "reservoir-writer.out->word-to-byte.in",
      "word-to-byte.out->byte-to-word.in",
      "byte-to-word.out->reservoir-reader.in"
    ))

    assert(contractParameters(entries("reservoir-writer").contract) == Map(
      "max-field-bits" -> "136", "word-bits" -> "64"))
    assert(contractParameters(entries("reservoir-reader").contract) == Map(
      "max-read-bits" -> "64", "word-bits" -> "64"))
    assert(entries("word-to-byte").identity.parameterSet.value == "none")
    assert(entries("byte-to-word").identity.parameterSet.value == "none")

    // The request/finish lifecycle is deliberately outside the data-only graph.
    val reader = entries("reservoir-reader")
    assert(reader.contract.inputs.map(_.name) == Vector("in", "request"))
    assert(graph.edges.forall(edge =>
      !(edge.consumer == reader.identity && edge.inputName == "request")))
    assert(input(reader.contract, "request").description.toLowerCase.contains(
      "authoritative parser schedule"))
    assert(input(reader.contract, "request").description.toLowerCase.contains(
      "finish"))
  }

  it should "accept the fixed storage chain and reject width or format substitutions" in {
    val writer64 = LsbReservoirContracts.writer(136, 64)
    val writer8 = LsbReservoirContracts.writer(7, 8)
    val reader64 = LsbReservoirContracts.reader(64, 64)
    val reader8 = LsbReservoirContracts.reader(7, 8)
    val serializer = LsbWordByteContracts.wordToByte
    val parser = LsbWordByteContracts.byteToWord
    val format = Some(LsbWordByteContracts.storageByteFormatIdentity)

    assert(TypeCompatibility.ports(
      output(writer64, "out"), input(serializer, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(parser, "out"), input(reader64, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(serializer, "out"),
      input(BytePackingContracts.packer(4, format), "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(BytePackingContracts.unpacker(4, format), "out"),
      input(parser, "in")) == TypeCompatibility.Direct)

    assert(TypeCompatibility.ports(
      output(writer8, "out"), input(serializer, "in"))
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.ports(
      output(parser, "out"), input(reader8, "in"))
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.ports(
      output(serializer, "out"),
      input(BytePackingContracts.packer(4, Some("example.format.other")), "in"))
      .isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "support widened logical reads and reject truly illegal reservoir bounds" in {
    assert(LsbWordByteInstanceGraphs.scheduledStoredBitPath(136, 65).isRight)
    assertThrows[IllegalArgumentException](
      LsbWordByteInstanceGraphs.scheduledStoredBitPath(0, 64))
    assertThrows[IllegalArgumentException](
      LsbWordByteInstanceGraphs.scheduledStoredBitPath(136, 0))
    assertThrows[IllegalArgumentException](
      LsbWordByteInstanceGraphs.scheduledStoredBitPath(Int.MaxValue, Int.MaxValue))
  }
}
