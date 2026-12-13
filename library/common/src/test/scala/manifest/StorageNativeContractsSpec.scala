/*
 * ReMoZ | manifest | StorageNativeContractsSpec
 *
 * - Describe every AddressedByteStore field and latency-neutral response.
 * - Type held addressed lookup and invisible sequential prefetch.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Contract, compatibility, and native-graph regression for reusable storage. */
class StorageNativeContractsSpec extends AnyFlatSpec {
  behavior of "native storage contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name")
    )

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name")
    )

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(p => p.name -> p.value).toMap

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  it should "describe every AddressedByteStore field and latency-neutral response" in {
    val registers = StorageContracts.addressedByteStore(17)
    val blockRam = StorageContracts.addressedByteStore(17, useBlockRam = true)

    assert(registers.inputs.map(_.name) == Vector("write", "read_request"))
    assert(registers.outputs.map(_.name) == Vector("read_response"))
    assert(input(registers, "write").payload == PayloadType.Record(
      StorageContracts.addressedByteWriteSchema,
      Vector(
        RecordParameterBinding("address-bits", "5"),
        RecordParameterBinding("capacity-bytes", "17"),
        RecordParameterBinding("data-bits", "8")
      )
    ))
    assert(input(registers, "read_request").payload == PayloadType.Record(
      StorageContracts.addressedByteReadRequestSchema,
      Vector(
        RecordParameterBinding("address-bits", "5"),
        RecordParameterBinding("capacity-bytes", "17")
      )
    ))
    assert(output(registers, "read_response").payload == PayloadType.Bytes(1))
    val write = input(registers, "write")
    val request = input(registers, "read_request")
    val response = output(registers, "read_response")
    assert(write.semantics.role == PortRole.Data)
    assert(request.semantics.role == PortRole.Metadata)
    assert(response.semantics.role == PortRole.Data)
    assert(Vector(write, request, response).forall(
      _.semantics.boundary == BoundarySemantics.Addressed))
    assert(Vector(write, request, response).forall(
      _.semantics.transfer == TransferProtocol.ValidPulse))
    assert(write.semantics.ordering == OrderingSemantics.ExplicitAddress)
    assert(request.semantics.ordering == OrderingSemantics.ExplicitAddress)
    assert(response.semantics.ordering == OrderingSemantics.InOrder)
    assert(response.description.contains("request cycle"))
    assert(response.description.contains("most recently written"))
    assert(output(blockRam, "read_response").description.contains("one cycle"))
    assert(registers.ports.map(p => p.payload -> p.semantics) ==
      blockRam.ports.map(p => p.payload -> p.semantics))
    assert(parameters(registers)("use-block-ram") == "false")
    assert(parameters(blockRam)("use-block-ram") == "true")
    assert(registers.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(registers.stateScope == StateScope.HistoryWindow)
    assert(registers.stallBehavior == StallBehavior.InternallyReserved)
    assert(registers.correctness == CorrectnessClass.Exact)
    assert(registers.maxOutputPerInput.contains(1))
    assert(registers.inverse.isEmpty)
    assert(registers.reuseScope == ReuseScope.GenericPrimitive)
    assert(CategoryContractPolicy.validate(registers).isEmpty)
    assert(CategoryContractPolicy.validate(blockRam).isEmpty)
  }

  it should "type held addressed lookup and invisible sequential prefetch" in {
    val prefetched = StorageContracts.prefetchedAddressedByteStore(
      4144,
      useBlockRam = true,
      enableSequentialPrefetch = true
    )
    val baseline = StorageContracts.prefetchedAddressedByteStore(
      4144,
      useBlockRam = true,
      enableSequentialPrefetch = false
    )

    assert(prefetched.inputs.map(_.name) == Vector("write", "lookup"))
    assert(prefetched.outputs.map(_.name) == Vector("data"))
    assert(input(prefetched, "lookup").payload == PayloadType.Record(
      StorageContracts.addressedByteReadRequestSchema,
      Vector(
        RecordParameterBinding("address-bits", "13"),
        RecordParameterBinding("capacity-bytes", "4144")
      )
    ))
    assert(output(prefetched, "data").payload == PayloadType.Bytes(1))
    assert(input(prefetched, "lookup").semantics.transfer ==
      TransferProtocol.RequestResponse)
    assert(output(prefetched, "data").semantics.transfer ==
      TransferProtocol.RequestResponse)
    assert(output(prefetched, "data").description.contains("held stable"))
    assert(output(prefetched, "data").description.contains(
      "never externally visible"))
    assert(prefetched.ports.map(port => port.payload -> port.semantics) ==
      baseline.ports.map(port => port.payload -> port.semantics))
    assert(parameters(prefetched)("enable-sequential-prefetch") == "true")
    assert(parameters(baseline)("enable-sequential-prefetch") == "false")
    assert(prefetched.reuseScope == ReuseScope.GenericPrimitive)
    assert(prefetched.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(prefetched).isEmpty)
    assert(CategoryContractPolicy.validate(baseline).isEmpty)
  }

  it should "describe tagged synchronous reads without erasing capacity or tags" in {
    val store = StorageContracts.synchronousByteStore(
      maxBytes = 8192,
      tagBits = 2,
      responseDepth = 3
    )

    assert(store.inputs.map(_.name) == Vector("write", "read"))
    assert(store.outputs.map(_.name) == Vector("out"))
    assert(input(store, "write").payload == PayloadType.Record(
      StorageContracts.addressedByteWriteSchema,
      Vector(
        RecordParameterBinding("address-bits", "13"),
        RecordParameterBinding("capacity-bytes", "8192"),
        RecordParameterBinding("data-bits", "8")
      )
    ))
    assert(input(store, "read").payload == PayloadType.Record(
      StorageContracts.taggedByteReadRequestSchema,
      Vector(
        RecordParameterBinding("address-bits", "13"),
        RecordParameterBinding("capacity-bytes", "8192"),
        RecordParameterBinding("tag-bits", "2")
      )
    ))
    assert(output(store, "out").payload == PayloadType.Record(
      StorageContracts.taggedByteResponseSchema,
      Vector(
        RecordParameterBinding("data-bits", "8"),
        RecordParameterBinding("tag-bits", "2")
      )
    ))
    val write = input(store, "write")
    val request = input(store, "read")
    val response = output(store, "out")
    assert(write.semantics.role == PortRole.Data)
    assert(request.semantics.role == PortRole.Metadata)
    assert(response.semantics.role == PortRole.Data)
    assert(Vector(write, request, response).forall(
      _.semantics.boundary == BoundarySemantics.Addressed))
    assert(Vector(write, request, response).forall(
      _.semantics.transfer == TransferProtocol.ReadyValid))
    assert(write.semantics.ordering == OrderingSemantics.ExplicitAddress)
    assert(request.semantics.ordering == OrderingSemantics.ExplicitAddress)
    assert(response.semantics.ordering == OrderingSemantics.InOrder)
    assert(store.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(store.stateScope == StateScope.HistoryWindow)
    assert(store.stallBehavior == StallBehavior.InternallyReserved)
    assert(store.correctness == CorrectnessClass.Exact)
    assert(store.maxOutputPerInput.contains(1))
    assert(store.inverse.isEmpty)
    assert(store.reuseScope == ReuseScope.GenericPrimitive)
    assert(parameters(store) == Map(
      "max-bytes" -> "8192",
      "response-depth" -> "3",
      "tag-bits" -> "2"
    ))
    assert(CategoryContractPolicy.validate(store).isEmpty)
  }

  it should "type scalar FIFO data, occupancy, framing, and stored-bit formats" in {
    val formats = Vector[ScalarFormat](
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(32),
      ScalarFormat.Fixed(16, 8, signed = true),
      ScalarFormat.binary16,
      ScalarFormat.binary32,
      ScalarFormat.BFloat16,
      ScalarFormat.Opaque(13, "example.scalar.detector-word")
    )

    formats.foreach { format =>
      val fifo = StorageContracts.synchronousScalarFifo(
        format = format,
        boundary = BoundarySemantics.Frame,
        entries = 64,
        responseDepth = 3,
        useExplicitBlockRam = true
      )
      val expected = PayloadType.Scalar(
        format,
        envelope = ScalarEnvelope.BareDecoupled
      )
      assert(input(fifo, "enq").payload == expected)
      assert(output(fifo, "deq").payload == expected)
      assert(input(fifo, "enq").semantics == output(fifo, "deq").semantics)
      assert(output(fifo, "count").payload == PayloadType.Record(
        StorageContracts.fifoOccupancySchema,
        Vector(
          RecordParameterBinding("capacity-items", "64"),
          RecordParameterBinding("count-bits", "7")
        )
      ))
      assert(output(fifo, "count").semantics.role == PortRole.Status)
      assert(output(fifo, "count").semantics.transfer ==
        TransferProtocol.Combinational)
      assert(fifo.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(fifo.stateScope == StateScope.Frame)
      assert(fifo.correctness == CorrectnessClass.Structural)
      assert(fifo.inverse.contains(StorageContracts.synchronousScalarFifoIdentity))
      assert(CategoryContractPolicy.validate(fifo).isEmpty)
    }

    val representative = StorageContracts.synchronousScalarFifo(
      ScalarFormat.binary32,
      boundary = BoundarySemantics.Frame,
      entries = 64
    )
    assert(ModuleRegistry.build(Seq(RegistryEntry(representative))).isRight)
  }

  it should "distinguish capacity, tag, format, boundary, and memory instances" in {
    val depthFive = StorageContracts.addressedByteStore(5)
    val depthEight = StorageContracts.addressedByteStore(8)
    val tagCapacity17 = StorageContracts.synchronousByteStore(17, 2, 3)
    val tagTwo = StorageContracts.synchronousByteStore(32, 2, 3)
    val tagThree = StorageContracts.synchronousByteStore(32, 3, 3)
    val uint = StorageContracts.synchronousScalarFifo(
      ScalarFormat.UInt(32), BoundarySemantics.Beat, entries = 64)
    val floating = StorageContracts.synchronousScalarFifo(
      ScalarFormat.binary32, BoundarySemantics.Beat, entries = 64)
    val frame = StorageContracts.synchronousScalarFifo(
      ScalarFormat.UInt(32), BoundarySemantics.Frame, entries = 64)
    val explicitMemory = StorageContracts.synchronousScalarFifo(
      ScalarFormat.UInt(32), BoundarySemantics.Beat, entries = 64,
      useExplicitBlockRam = true)
    val responseFour = StorageContracts.synchronousScalarFifo(
      ScalarFormat.UInt(32), BoundarySemantics.Beat, entries = 64,
      responseDepth = 4)

    assert(TypeCompatibility.payload(
      input(depthFive, "write").payload,
      input(depthEight, "write").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      input(depthFive, "read_request").payload,
      input(depthEight, "read_request").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      input(tagCapacity17, "read").payload,
      input(tagTwo, "read").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      input(tagTwo, "read").payload,
      input(tagThree, "read").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      output(tagTwo, "out").payload,
      output(tagThree, "out").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    val numeric = TypeCompatibility.payload(
      output(uint, "deq").payload,
      input(floating, "enq").payload
    )
    assert(numeric.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(numeric.toString.contains("changes numeric representation"))

    val distinctInstances = Vector(
      depthFive, depthEight, tagCapacity17, tagTwo, tagThree, uint, floating,
      frame, explicitMemory, responseFour
    )
    val identities = distinctInstances.zipWithIndex.map { case (contract, index) =>
      ModuleInstanceIdentity.requireForContract(
        "instance-" + index,
        contract
      ).parameterSet.value
    }
    assert(identities.distinct.size == identities.size)
  }

  it should "require explicit protocol adaptation around addressed storage" in {
    val store = StorageContracts.addressedByteStore(64)
    val buffer = ElasticBufferContracts.buffer(
      PayloadType.Bytes(1),
      boundary = BoundarySemantics.Beat
    )
    val result = TypeCompatibility.ports(
      output(store, "read_response"),
      input(buffer, "in")
    )

    assert(result.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(result.toString.contains("transfer, boundary, or ordering"))
    assert(TypeCompatibility.payload(
      output(store, "read_response").payload,
      input(store, "write").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "build the fully native FixedInt32 parser FIFO serializer data path" in {
    val graph = requireGraph(
      StorageInstanceGraphs.fixedInt32ScalarFifoRoundTrip(
        maxItems = 4096,
        frameIdBits = 16,
        fifoEntries = 64,
        responseDepth = 3,
        useExplicitBlockRam = true
      )
    )

    assert(graph.identity ==
      StorageInstanceGraphs.fixedInt32ScalarFifoRoundTripIdentity)
    assert(graph.nodeCount == 3)
    assert(graph.edgeCount == 2)
    assert(graph.nativeNodeCount == 3)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("parser", "scalar-fifo", "serializer"))
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "parser.out->scalar-fifo.enq",
      "scalar-fifo.deq->serializer.in"
    ))
  }

  it should "describe the explicit block RAM without inventing a response handshake" in {
    val format = ScalarFormat.binary32
    val ram = StorageContracts.explicitBlockRam1R1W(depth = 4096, format = format)

    assert(ram.inputs.map(_.name) == Vector(
      "read_enable", "read_address", "write_enable", "write_address", "write_data"
    ))
    assert(ram.outputs.map(_.name) == Vector("read_data"))
    assert(input(ram, "read_enable").payload ==
      PayloadType.Bits(1, BitOrder.LeastSignificantFirst))
    assert(input(ram, "read_address").payload ==
      PayloadType.Bits(12, BitOrder.LeastSignificantFirst))
    val scalar = PayloadType.Scalar(
      format,
      envelope = ScalarEnvelope.BareCombinational
    )
    assert(input(ram, "write_data").payload == scalar)
    assert(output(ram, "read_data").payload == scalar)
    assert(ram.ports.forall(
      _.semantics.transfer == TransferProtocol.Combinational
    ))
    assert(ram.ports.forall(
      _.semantics.boundary == BoundarySemantics.Addressed
    ))
    assert(input(ram, "write_address").semantics.ordering ==
      OrderingSemantics.ExplicitAddress)
    assert(output(ram, "read_data").semantics.ordering ==
      OrderingSemantics.InOrder)
    assert(output(ram, "read_data").description.contains("preceding enabled read"))
    assert(ram.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(ram.stateScope == StateScope.HistoryWindow)
    assert(ram.stallBehavior == StallBehavior.InternallyReserved)
    assert(ram.correctness == CorrectnessClass.Exact)
    assert(ram.inverse.isEmpty)
    assert(ram.reuseScope == ReuseScope.GenericPrimitive)
    assert(parameters(ram) == Map(
      "depth" -> "4096",
      "format" -> ScalarFormat.binary32.canonicalName
    ))
    assert(CategoryContractPolicy.validate(ram).isEmpty)
    assert(ModuleRegistry.build(Seq(RegistryEntry(ram))).isRight)
  }

  it should "keep equal-width RAM datatypes distinct and reject bad capacities" in {
    val uint16 = StorageContracts.explicitBlockRam1R1W(
      64, ScalarFormat.UInt(16))
    val binary16 = StorageContracts.explicitBlockRam1R1W(
      64, ScalarFormat.binary16)
    val depth32 = StorageContracts.explicitBlockRam1R1W(
      32, ScalarFormat.UInt(16))

    val reinterpretation = TypeCompatibility.payload(
      output(uint16, "read_data").payload,
      input(binary16, "write_data").payload
    )
    assert(reinterpretation.isInstanceOf[
      TypeCompatibility.ExplicitAdapterRequired])
    assert(reinterpretation.toString.contains("changes numeric representation"))
    val addressResize = TypeCompatibility.payload(
      input(uint16, "read_address").payload,
      input(depth32, "read_address").payload
    )
    assert(addressResize.isInstanceOf[
      TypeCompatibility.ExplicitAdapterRequired])
    assert(addressResize.toString.contains("bitstream adapter required"))
    assert(parameters(uint16) != parameters(binary16))
    assertThrows[IllegalArgumentException] {
      StorageContracts.explicitBlockRam1R1W(1, ScalarFormat.UInt(8))
    }
    assertThrows[IllegalArgumentException] {
      StorageContracts.explicitBlockRam1R1W(2, null)
    }
  }

  it should "reject unsupported storage parameters and FIFO boundaries" in {
    assertThrows[IllegalArgumentException](
      StorageContracts.addressedByteStore(1))
    assertThrows[IllegalArgumentException](
      StorageContracts.synchronousByteStore(maxBytes = 1))
    assertThrows[IllegalArgumentException](
      StorageContracts.synchronousByteStore(tagBits = 0))
    assertThrows[IllegalArgumentException](
      StorageContracts.synchronousByteStore(responseDepth = 1))
    assertThrows[IllegalArgumentException](
      StorageContracts.synchronousScalarFifo(
        ScalarFormat.UInt(8), entries = 1))
    assertThrows[IllegalArgumentException](
      StorageContracts.synchronousScalarFifo(
        ScalarFormat.UInt(8), entries = 2, responseDepth = 1))
    assertThrows[IllegalArgumentException](
      StorageContracts.synchronousScalarFifo(
        ScalarFormat.UInt(8), BoundarySemantics.Addressed, entries = 2))
    assertThrows[IllegalArgumentException](
      StorageContracts.synchronousScalarFifo(
        ScalarFormat.UInt(8), BoundarySemantics.Configuration, entries = 2))
    assertThrows[IllegalArgumentException](
      StorageContracts.synchronousScalarFifo(
        ScalarFormat.UInt(8), boundary = null, entries = 2))
    assertThrows[IllegalArgumentException](
      StorageContracts.synchronousScalarFifo(
        null, entries = 2))
  }
}
