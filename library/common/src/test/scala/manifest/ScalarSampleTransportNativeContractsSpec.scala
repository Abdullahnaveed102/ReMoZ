/*
 * ReMoZ | manifest | ScalarSampleTransportNativeContractsSpec
 *
 * - Type exact opaque patterns and distinct byte grammars at every RTL width.
 * - Lock ports, protocol semantics, errors, policy, and exact inverse bounds.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native contracts and exact data-only graphs for the low-level pair. */
class ScalarSampleTransportNativeContractsSpec extends AnyFlatSpec {
  behavior of "native low-level scalar-sample transport contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name"))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name"))

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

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

  it should "type exact opaque patterns and distinct byte grammars at every RTL width" in {
    Seq(8, 16, 32).foreach { sampleBits =>
      val serializer = ScalarSampleTransportContracts.serializer(sampleBits)
      val parser = ScalarSampleTransportContracts.parser(sampleBits)
      val scalar = PayloadType.Scalar(
        ScalarFormat.Opaque(
          sampleBits,
          "modularhwcomp.scalar.sample-bit-pattern"
        ),
        lanes = 1,
        envelope = ScalarEnvelope.FramedSampleBeat
      )
      val bytes = PayloadType.Bytes(
        1,
        Some(s"modularhwcomp.format.scalar-sample-little-endian.bits-$sampleBits")
      )

      assert(ScalarSampleTransportContracts.storedPattern(sampleBits) ==
        scalar.format)
      assert(ScalarSampleTransportContracts.scalarPayload(sampleBits) == scalar)
      assert(ScalarSampleTransportContracts.bytePayload(sampleBits) == bytes)
      assert(input(serializer, "in").payload == scalar)
      assert(output(serializer, "out").payload == bytes)
      assert(input(parser, "in").payload == bytes)
      assert(output(parser, "out").payload == scalar)
      assert(parameters(serializer) == Map(
        "lanes" -> "1", "sample-bits" -> sampleBits.toString))
      assert(parameters(parser) == parameters(serializer))
      assert(TypeCompatibility.ports(
        output(serializer, "out"), input(parser, "in")) ==
        TypeCompatibility.Direct)
    }

    assert(ScalarSampleTransportContracts.bytePayload(8) !=
      ScalarSampleTransportContracts.bytePayload(16))
    assert(ScalarSampleTransportContracts.bytePayload(16) !=
      ScalarSampleTransportContracts.bytePayload(32))
  }

  it should "lock ports, protocol semantics, errors, policy, and exact inverse bounds" in {
    Seq(8, 16, 32).foreach { sampleBits =>
      val serializer = ScalarSampleTransportContracts.serializer(sampleBits)
      val parser = ScalarSampleTransportContracts.parser(sampleBits)

      assert(serializer.inputs.map(_.name) == Vector("in"))
      assert(serializer.outputs.map(_.name) == Vector("out", "error"))
      assert(parser.inputs.map(_.name) == Vector("in"))
      assert(parser.outputs.map(_.name) == Vector("out", "error"))

      Seq(serializer, parser).foreach { contract =>
        assert(contract.category == ModuleCategory.InterfaceAdapter)
        assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
        assert(contract.stateScope == StateScope.Frame)
        assert(contract.stallBehavior == StallBehavior.InternallyReserved)
        assert(contract.correctness == CorrectnessClass.Exact)
        assert(contract.reuseScope == ReuseScope.GenericPrimitive)
        assert(contract.legacy.isEmpty)
        assert(CategoryContractPolicy.validate(contract).isEmpty,
          s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}")

        Seq(input(contract, "in"), output(contract, "out")).foreach { port =>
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
        assert(error.description.contains("next-cycle one-cycle ProtocolViolation"))
        assert(error.description.contains("fresh frame may start during the pulse"))
      }

      assert(serializer.maxOutputPerInput.contains(sampleBits / 8))
      assert(parser.maxOutputPerInput.contains(1))
      assert(serializer.inverse.contains(parser.identity))
      assert(parser.inverse.contains(serializer.identity))
    }
  }

  it should "state whole-sample framing, truncation, and recovery boundaries" in {
    val serializer = ScalarSampleTransportContracts.serializer(32)
    val parser = ScalarSampleTransportContracts.parser(32)

    assert(input(serializer, "in").description.contains("nonempty"))
    assert(input(serializer, "in").description.contains("nSamples is exactly one"))
    assert(input(serializer, "in").description.contains("no truncation timeout"))
    assert(output(serializer, "out").description.contains(
      "exactly 4 scalar byte(s)"))
    assert(output(serializer, "out").description.contains(
      "least-significant byte first"))
    assert(output(serializer, "error").description.contains(
      "malformed sample emits no bytes"))
    assert(output(serializer, "error").description.contains(
      "without retracting prior bytes"))

    assert(input(parser, "in").description.contains(
      "exactly 4 little-endian byte(s) per sample"))
    assert(input(parser, "in").description.contains(
      "frameEnd occurs only on a complete sample boundary"))
    assert(input(parser, "in").description.contains("no truncation timeout"))
    assert(output(parser, "out").description.contains(
      "exact reconstructed"))
    assert(output(parser, "error").description.contains(
      "partial-sample frameEnd"))
    assert(output(parser, "error").description.contains(
      "partial sample is discarded"))
    assert(output(parser, "error").description.contains(
      "without retracting prior complete samples"))
  }

  it should "reject unsupported physical widths before contracts or graphs exist" in {
    Seq(0, 7, 9, 64).foreach { sampleBits =>
      assertThrows[IllegalArgumentException](
        ScalarSampleTransportContracts.serializer(sampleBits))
      assertThrows[IllegalArgumentException](
        ScalarSampleTransportContracts.parser(sampleBits))
      assertThrows[IllegalArgumentException](
        ScalarSampleTransportInstanceGraphs.roundTrip(sampleBits))
      assertThrows[IllegalArgumentException](
        ScalarSampleTransportInstanceGraphs.packedRoundTrip(sampleBits, 4))
    }
    assertThrows[IllegalArgumentException](
      ScalarSampleTransportInstanceGraphs.packedRoundTrip(16, 0))
  }

  it should "require an explicit semantic boundary to every equal-width numeric type" in {
    val opaque16 = ScalarSampleTransportContracts.scalarPayload(16)
    val numeric16 = Seq(
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.binary16,
      ScalarFormat.BFloat16,
      ScalarFormat.Fixed(16, 8, signed = true)
    )

    numeric16.foreach { format =>
      val compatibility = TypeCompatibility.payload(
        opaque16,
        PayloadType.Scalar(
          format,
          lanes = 1,
          envelope = ScalarEnvelope.FramedSampleBeat
        )
      )
      assert(!compatibility.directlyConnectable)
      assert(compatibility.isInstanceOf[
        TypeCompatibility.ExplicitAdapterRequired])
    }

    val lowLevelBytes = ScalarSampleTransportContracts.bytePayload(16)
    val typedBytes = output(
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16),
      "out"
    ).payload
    assert(lowLevelBytes != typedBytes)
    assert(TypeCompatibility.payload(lowLevelBytes, typedBytes)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "build the exact two-node low-level data round trip" in {
    Seq(8, 16, 32).foreach { sampleBits =>
      val graph = requireGraph(
        ScalarSampleTransportInstanceGraphs.roundTrip(sampleBits))
      val entries = graphEntries(graph)

      assert(graph.identity ==
        ScalarSampleTransportInstanceGraphs.roundTripIdentity)
      assert(graph.nodeCount == 2)
      assert(graph.edgeCount == 1)
      assert(graph.isFullyNative)
      assert(entries.keySet == Set("serializer", "parser"))
      assert(parameters(entries("serializer").contract)("sample-bits") ==
        sampleBits.toString)
      assert(parameters(entries("parser").contract) ==
        parameters(entries("serializer").contract))
      assert(graph.edges.map(edge =>
        s"${edge.producer.instanceKey}.${edge.outputName}->" +
          s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
        "serializer.out->parser.in"
      ))
    }
  }

  it should "preserve the exact width-specific byte grammar through packing" in {
    val graph = requireGraph(
      ScalarSampleTransportInstanceGraphs.packedRoundTrip(16, 4))
    val entries = graphEntries(graph)
    val expectedFormat = Some(
      ScalarSampleTransportContracts.byteFormatIdentity(16))

    assert(graph.identity ==
      ScalarSampleTransportInstanceGraphs.packedRoundTripIdentity)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 3)
    assert(graph.isFullyNative)
    assert(entries.keySet == Set(
      "serializer", "byte-packer", "byte-unpacker", "parser"))
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "serializer.out->byte-packer.in",
      "byte-packer.out->byte-unpacker.in",
      "byte-unpacker.out->parser.in"
    ))

    assert(output(entries("serializer").contract, "out").payload ==
      PayloadType.Bytes(1, expectedFormat))
    assert(output(entries("byte-packer").contract, "out").payload ==
      PayloadType.Bytes(4, expectedFormat))
    assert(input(entries("byte-unpacker").contract, "in").payload ==
      PayloadType.Bytes(4, expectedFormat))
    assert(input(entries("parser").contract, "in").payload ==
      PayloadType.Bytes(1, expectedFormat))
  }
}
