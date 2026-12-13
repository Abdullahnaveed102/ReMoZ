/*
 * ReMoZ | manifest | LsbReservoirNativeContractsSpec
 *
 * - Declare the exact PEH seven-bit field and eight-bit word service.
 * - Declare the exact zfp 136-to-64 writer and 64-bit read service.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Locks the native LSB reservoir boundary without pretending that the physical
  * word edge preserves logical field boundaries. The external parser remains
  * responsible for read lengths, wide-field segmentation, and final finish.
  */
class LsbReservoirNativeContractsSpec extends AnyFlatSpec {
  behavior of "native LSB reservoir contracts"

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

  private def recordSchema(payload: PayloadType): String =
    payload.asInstanceOf[PayloadType.Record].schemaIdentity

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

  it should "declare the exact PEH seven-bit field and eight-bit word service" in {
    val writer = LsbReservoirContracts.writer(7, 8)
    val reader = LsbReservoirContracts.reader(7, 8)

    assert(writer.inputs.map(_.name) == Vector("in"))
    assert(writer.outputs.map(_.name) == Vector("out"))
    assert(reader.inputs.map(_.name) == Vector("in", "request"))
    assert(reader.outputs.map(_.name) == Vector("out", "error"))

    val field = input(writer, "in").payload
    val word = output(writer, "out").payload
    val request = input(reader, "request").payload
    val response = output(reader, "out").payload

    assert(recordSchema(field) == LsbReservoirContracts.bitFieldSchema)
    assert(recordSchema(word) == LsbReservoirContracts.bitWordSchema)
    assert(recordSchema(request) == LsbReservoirContracts.readRequestSchema)
    assert(recordSchema(response) == LsbReservoirContracts.readResponseSchema)
    assert(recordParameters(field) == Map(
      "bit-count-bits" -> "3",
      "bit-count-rule" -> "one-through-max",
      "bit-order" -> "lsb-first",
      "data-bits" -> "7",
      "frame-end-bits" -> "1",
      "frame-start-bits" -> "1",
      "framing" -> "start-end-markers",
      "max-field-bits" -> "7",
      "unused-high-bits" -> "zero",
      "zero-length-frame" -> "unsupported"
    ))
    assert(recordParameters(word) == Map(
      "bit-order" -> "lsb-first",
      "data-bits" -> "8",
      "frame-end-bits" -> "1",
      "frame-start-bits" -> "1",
      "framing" -> "start-end-markers",
      "nonfinal-count-rule" -> "full-word",
      "terminal-count-rule" -> "one-through-word",
      "terminal-padding" -> "zero-high-bits",
      "valid-count-bits" -> "4",
      "word-bits" -> "8",
      "zero-length-frame" -> "unsupported"
    ))
    assert(recordParameters(request) == Map(
      "bit-count-bits" -> "3",
      "finish-count" -> "zero",
      "finish-flag" -> "true",
      "max-read-bits" -> "7",
      "normal-count-rule" -> "one-through-max"
    ))
    assert(recordParameters(response) == Map(
      "bit-count-bits" -> "3",
      "data-bits" -> "7",
      "finish-count" -> "zero",
      "finish-data" -> "zero",
      "finish-frame-end" -> "true",
      "max-read-bits" -> "7",
      "normal-frame-end" -> "false",
      "unused-high-bits" -> "zero"
    ))
    assert(input(reader, "in").payload == word)
  }

  it should "declare the exact zfp 136-to-64 writer and 64-bit read service" in {
    val writer = LsbReservoirContracts.writer(136, 64)
    val reader = LsbReservoirContracts.reader(64, 64)

    val fieldParameters = recordParameters(input(writer, "in").payload)
    val wordParameters = recordParameters(output(writer, "out").payload)
    val requestParameters = recordParameters(input(reader, "request").payload)
    val responseParameters = recordParameters(output(reader, "out").payload)

    assert(fieldParameters("max-field-bits") == "136")
    assert(fieldParameters("data-bits") == "136")
    assert(fieldParameters("bit-count-bits") == "8")
    assert(wordParameters("word-bits") == "64")
    assert(wordParameters("data-bits") == "64")
    assert(wordParameters("valid-count-bits") == "7")
    assert(requestParameters("max-read-bits") == "64")
    assert(requestParameters("bit-count-bits") == "7")
    assert(responseParameters("max-read-bits") == "64")
    assert(responseParameters("data-bits") == "64")
    assert(responseParameters("bit-count-bits") == "7")
    assert(output(writer, "out").payload == input(reader, "in").payload)
    assert(input(writer, "in").payload != output(reader, "out").payload)
  }

  it should "declare and connect the selected 64-bit byte-fed service" in {
    val writer = LsbReservoirContracts.writer(64, 8)
    val reader = LsbReservoirContracts.reader(64, 8)

    Vector(writer, reader).foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.schema.revision == SchemaRevision(1, 7))
      assert(contract.contractRevision == SchemaRevision(1, 1))
    }
    assert(output(writer, "out").payload == input(reader, "in").payload)
    assert(LsbReservoirContracts.writerMaximumWords(64, 8) == 9)
    assert(input(reader, "in").description.contains(
      "64-bit field/eight-bit word service"))
    assert(input(reader, "request").description.contains(
      "bypass the reservoir"))
    assert(input(reader, "request").description.contains(
      "accepted and rejected immediately without waiting for input"))

    val graph = requireGraph(
      LsbReservoirInstanceGraphs.scheduledBitstreamPath(64, 64, 8))
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }

  it should "lock category policy, conditional inverses, parameters, and bounds" in {
    val pehWriter = LsbReservoirContracts.writer(7, 8)
    val pehReader = LsbReservoirContracts.reader(7, 8)
    val zfpWriter = LsbReservoirContracts.writer(136, 64)
    val zfpReader = LsbReservoirContracts.reader(64, 64)
    val contracts = Vector(pehWriter, pehReader, zfpWriter, zfpReader)

    contracts.foreach { contract =>
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty)
    }

    assert(pehWriter.inverse.contains(LsbReservoirContracts.readerIdentity))
    assert(zfpWriter.inverse.contains(LsbReservoirContracts.readerIdentity))
    assert(pehReader.inverse.contains(LsbReservoirContracts.writerIdentity))
    assert(zfpReader.inverse.contains(LsbReservoirContracts.writerIdentity))
    assert(contractParameters(pehWriter) == Map(
      "max-field-bits" -> "7", "word-bits" -> "8"))
    assert(contractParameters(pehReader) == Map(
      "max-read-bits" -> "7", "word-bits" -> "8"))
    assert(contractParameters(zfpWriter) == Map(
      "max-field-bits" -> "136", "word-bits" -> "64"))
    assert(contractParameters(zfpReader) == Map(
      "max-read-bits" -> "64", "word-bits" -> "64"))

    assert(LsbReservoirContracts.writerMaximumWords(7, 8) == 2)
    assert(LsbReservoirContracts.writerMaximumWords(136, 64) == 4)
    assert(pehWriter.maxOutputPerInput.contains(2))
    assert(zfpWriter.maxOutputPerInput.contains(4))
    assert(pehReader.maxOutputPerInput.contains(1))
    assert(zfpReader.maxOutputPerInput.contains(1))

    import ImplementedModuleManifests._
    assert(lsbBitReservoirWriter(7, 8).maxOutputPerInput.contains(2))
    assert(lsbBitReservoirWriter(136, 64).maxOutputPerInput.contains(4))
    assert(lsbBitReservoirReader(7, 8).maxOutputPerInput.contains(1))
    assert(lsbBitReservoirReader(64, 64).maxOutputPerInput.contains(1))
  }

  it should "build two-node one-edge PEH and zfp data-only graphs" in {
    val peh = requireGraph(
      LsbReservoirInstanceGraphs.scheduledBitstreamPath(7, 7, 8))
    val zfp = requireGraph(
      LsbReservoirInstanceGraphs.scheduledBitstreamPath(136, 64, 64))

    Vector(peh, zfp).foreach { graph =>
      assert(graph.nodeCount == 2)
      assert(graph.edgeCount == 1)
      assert(graph.nativeNodeCount == 2)
      assert(graph.legacyNodeCount == 0)
      assert(graph.isFullyNative)
      assert(graph.registry.identities.map(_.instanceKey).toSet ==
        Set("writer", "reader"))
      val edge = graph.edges.head
      assert(edge.producer.instanceKey == "writer")
      assert(edge.outputName == "out")
      assert(edge.consumer.instanceKey == "reader")
      assert(edge.inputName == "in")
    }

    val pehEntries = peh.registry.identities.flatMap(peh.registry.entry)
      .map(item => item.identity.instanceKey -> item).toMap
    val zfpEntries = zfp.registry.identities.flatMap(zfp.registry.entry)
      .map(item => item.identity.instanceKey -> item).toMap
    assert(contractParameters(pehEntries("writer").contract)("max-field-bits") == "7")
    assert(contractParameters(pehEntries("reader").contract)("max-read-bits") == "7")
    assert(contractParameters(zfpEntries("writer").contract)("max-field-bits") == "136")
    assert(contractParameters(zfpEntries("reader").contract)("max-read-bits") == "64")
  }

  it should "require external read scheduling instead of claiming a field round trip" in {
    val writer = LsbReservoirContracts.writer(136, 64)
    val reader = LsbReservoirContracts.reader(64, 64)
    val writerInput = input(writer, "in")
    val writerOutput = output(writer, "out")
    val readerInput = input(reader, "in")
    val request = input(reader, "request")
    val response = output(reader, "out")

    assert(writerOutput.description.contains("no inter-field padding"))
    assert(request.description.contains("authoritative parser schedule"))
    assert(request.description.contains("finish"))
    assert(readerInput.description.contains("until finish"))
    assert(writerInput.description.contains("nonempty framed fields"))
    assert(recordParameters(writerInput.payload)("zero-length-frame") ==
      "unsupported")
    assert(recordParameters(writerOutput.payload)("zero-length-frame") ==
      "unsupported")

    val storageCaveat = readerInput.description.toLowerCase
    assert(storageCaveat.contains("storage"))
    assert(storageCaveat.contains("zero residual"))
    assert(storageCaveat.contains("finish"))

    assert(recordSchema(writerInput.payload) != recordSchema(response.payload))
    assert(TypeCompatibility.payload(writerInput.payload, response.payload)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "connect equal physical words but reject width and grammar mismatches" in {
    val writer8 = LsbReservoirContracts.writer(7, 8)
    val writer8DifferentFields = LsbReservoirContracts.writer(17, 8)
    val reader8 = LsbReservoirContracts.reader(7, 8)
    val reader8DifferentReads = LsbReservoirContracts.reader(4, 8)
    val reader64 = LsbReservoirContracts.reader(64, 64)

    assert(TypeCompatibility.ports(
      output(writer8, "out"), input(reader8, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(writer8DifferentFields, "out"), input(reader8, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(writer8, "out"), input(reader8DifferentReads, "in")) ==
      TypeCompatibility.Direct)

    val widthMismatch = TypeCompatibility.ports(
      output(writer8, "out"), input(reader64, "in"))
    assert(widthMismatch.isInstanceOf[TypeCompatibility.Incompatible])
    assert(widthMismatch.toString.contains("word-bits"))

    val msbWord = output(writer8, "out").payload
      .asInstanceOf[PayloadType.Record].copy(parameters =
        output(writer8, "out").payload.asInstanceOf[PayloadType.Record]
          .parameters.map(binding =>
            if (binding.name == "bit-order") binding.copy(value = "msb-first")
            else binding))
    val orderMismatch = TypeCompatibility.payload(
      output(writer8, "out").payload, msbWord)
    assert(orderMismatch.isInstanceOf[TypeCompatibility.Incompatible])
    assert(orderMismatch.toString.contains("bit-order"))
  }

  it should "give every parameterization a truthful distinct instance identity" in {
    val writer7 = entry("writer", LsbReservoirContracts.writer(7, 8))
    val writer17 = entry("writer", LsbReservoirContracts.writer(17, 8))
    val reader7 = entry("reader", LsbReservoirContracts.reader(7, 8))
    val reader4 = entry("reader", LsbReservoirContracts.reader(4, 8))

    assert(writer7.contract.identity == writer17.contract.identity)
    assert(reader7.contract.identity == reader4.contract.identity)
    assert(writer7.identity != writer17.identity)
    assert(reader7.identity != reader4.identity)
    assert(writer7.identity.parameterSet != writer17.identity.parameterSet)
    assert(reader7.identity.parameterSet != reader4.identity.parameterSet)
  }

  it should "reject empty, illegal, and overflow-prone reservoir bounds" in {
    val illegalFactories: Vector[() => Any] = Vector(
      () => LsbReservoirContracts.bitField(0),
      () => LsbReservoirContracts.bitWord(0),
      () => LsbReservoirContracts.readRequest(0),
      () => LsbReservoirContracts.readResponse(0),
      () => LsbReservoirContracts.writer(0, 8),
      () => LsbReservoirContracts.writer(7, 0),
      () => LsbReservoirContracts.reader(0, 8),
      () => LsbReservoirContracts.reader(7, 0),
      () => LsbReservoirContracts.writerMaximumWords(0, 8),
      () => LsbReservoirContracts.writerMaximumWords(7, 0),
      () => LsbReservoirInstanceGraphs.scheduledBitstreamPath(0, 7, 8),
      () => LsbReservoirInstanceGraphs.scheduledBitstreamPath(7, 7, 0)
    )
    illegalFactories.foreach(factory =>
      assertThrows[IllegalArgumentException](factory()))

    val overflowFactories: Vector[() => Any] = Vector(
      () => LsbReservoirContracts.bitField(Int.MaxValue),
      () => LsbReservoirContracts.bitWord(Int.MaxValue),
      () => LsbReservoirContracts.readRequest(Int.MaxValue),
      () => LsbReservoirContracts.readResponse(Int.MaxValue),
      () => LsbReservoirContracts.writer(Int.MaxValue - 1, 2),
      () => LsbReservoirContracts.writerMaximumWords(Int.MaxValue - 1, 2),
      () => LsbReservoirContracts.reader(Int.MaxValue - 2, 2),
      () => LsbReservoirContracts.reader(
        1, Int.MaxValue / 2 + 1)
    )
    overflowFactories.foreach(factory =>
      assertThrows[IllegalArgumentException](factory()))
  }
}
