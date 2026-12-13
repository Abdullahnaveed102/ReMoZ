/*
 * ReMoZ | manifest | FramedFloatingSortableKeyNativeContractsSpec
 *
 * - Derive exact framed source and opaque-key payloads at every lane count.
 * - Lock frame protocol, exact stateless behavior, and the numeric-policy boundary.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.FloatingSortableKey
import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Locks the native framed contracts and their exact reciprocal/structural
  * graphs.  The RTL datapath behavior is covered separately; this suite makes
  * the composition boundary machine-checkable.
  */
class FramedFloatingSortableKeyNativeContractsSpec extends AnyFlatSpec {
  behavior of "native framed floating sortable-key contracts"

  private val supported = Vector[ScalarFormat](
    ScalarFormat.binary16,
    ScalarFormat.BFloat16,
    ScalarFormat.binary32
  )

  private val expectedKeys = Map[ScalarFormat, ScalarFormat.Opaque](
    ScalarFormat.binary16 -> FloatingSortableKey.binary16KeyFormat,
    ScalarFormat.BFloat16 -> FloatingSortableKey.bfloat16KeyFormat,
    ScalarFormat.binary32 -> FloatingSortableKey.binary32KeyFormat
  )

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

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  it should "derive exact framed source and opaque-key payloads at every lane count" in {
    supported.foreach { format =>
      Seq(1, 2, 4, 7).foreach { lanes =>
        val encoder = FramedFloatingSortableKeyContracts.encoder(format, lanes)
        val decoder = FramedFloatingSortableKeyContracts.decoder(format, lanes)
        val key = expectedKeys(format)
        val sourcePayload = PayloadType.Scalar(
          format, lanes, ScalarEnvelope.FramedSampleBeat)
        val keyPayload = PayloadType.Scalar(
          key, lanes, ScalarEnvelope.FramedSampleBeat)

        assert(FramedFloatingSortableKeyContracts.keyFormat(format) == key)
        assert(key.storageBits == format.storageBits)
        assert(!key.isNumeric)
        assert(input(encoder, "in").payload == sourcePayload)
        assert(output(encoder, "out").payload == keyPayload)
        assert(input(decoder, "in").payload == keyPayload)
        assert(output(decoder, "out").payload == sourcePayload)
        assert(parameters(encoder) == Map(
          "format" -> format.canonicalName,
          "lanes" -> lanes.toString
        ))
        assert(parameters(decoder) == parameters(encoder))
      }
    }
  }

  it should "lock frame protocol, exact stateless behavior, and the numeric-policy boundary" in {
    val frameData = PortSemantics(
      role = PortRole.Data,
      transfer = TransferProtocol.ReadyValid,
      boundary = BoundarySemantics.Frame,
      ordering = OrderingSemantics.InOrder
    )

    supported.foreach { format =>
      val encoder = FramedFloatingSortableKeyContracts.encoder(format, lanes = 4)
      val decoder = FramedFloatingSortableKeyContracts.decoder(format, lanes = 4)

      assert(encoder.identity.value ==
        "modularhwcomp.generic.adapter.framed-floating-sortable-key-encoder")
      assert(decoder.identity.value ==
        "modularhwcomp.generic.adapter.framed-floating-sortable-key-decoder")
      assert(encoder.contractRevision == SchemaRevision(1, 0))
      assert(decoder.contractRevision == SchemaRevision(1, 0))
      assert(encoder.inputs.map(_.name) == Vector("in"))
      assert(encoder.outputs.map(_.name) == Vector("out"))
      assert(decoder.inputs.map(_.name) == Vector("in"))
      assert(decoder.outputs.map(_.name) == Vector("out"))

      Vector(encoder, decoder).foreach { contract =>
        assert(contract.category == ModuleCategory.InterfaceAdapter)
        assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
        assert(contract.stateScope == StateScope.Stateless)
        assert(contract.stallBehavior == StallBehavior.FullyStallable)
        assert(contract.correctness == CorrectnessClass.Exact)
        assert(contract.maxOutputPerInput.contains(1))
        assert(contract.reuseScope == ReuseScope.GenericPrimitive)
        assert(contract.legacy.isEmpty)
        assert(contract.numericOperationPolicy.isEmpty)
        assert(input(contract, "in").semantics == frameData)
        assert(output(contract, "out").semantics == frameData)
        assert(CategoryContractPolicy.validate(contract).isEmpty,
          contract.identity.toString + ": " +
            CategoryContractPolicy.validate(contract).mkString(", "))
      }

      assert(encoder.inverse.contains(
        FramedFloatingSortableKeyContracts.decoderIdentity))
      assert(decoder.inverse.contains(
        FramedFloatingSortableKeyContracts.encoderIdentity))
    }
  }

  it should "state the active-prefix, canonical-padding, and representation-only guarantees" in {
    val encoder = FramedFloatingSortableKeyContracts.encoder(
      ScalarFormat.binary32, lanes = 4)
    val decoder = FramedFloatingSortableKeyContracts.decoder(
      ScalarFormat.binary32, lanes = 4)
    val encoderIn = input(encoder, "in").description.toLowerCase
    val encoderOut = output(encoder, "out").description.toLowerCase
    val decoderIn = input(decoder, "in").description.toLowerCase
    val decoderOut = output(decoder, "out").description.toLowerCase

    Seq(encoderIn, decoderIn).foreach { description =>
      assert(description.contains("contiguous low-index prefix"))
      assert(description.contains("nsamples"))
      assert(description.contains("[1, lanes]"))
      assert(description.contains("inactive input lane"))
      assert(description.contains("canonical zero"))
    }
    Seq(encoderOut, decoderOut).foreach { description =>
      assert(description.contains("both frame markers preserved"))
      assert(description.contains("inactive output lane"))
      assert(description.contains("canonical zero"))
      assert(description.contains("no "))
      assert(description.contains("arithmetic"))
      assert(description.contains("totalorder"))
      assert(description.contains("rounding"))
      assert(description.contains("lossy transform"))
    }
    assert(encoderOut.contains("exact format-specific sortable key"))
    assert(encoderOut.contains("all-pattern bijection"))
    assert(decoderOut.contains("exact reconstructed stored-bit pattern"))
    assert(decoderOut.contains("signed zeros"))
    assert(decoderOut.contains("nan sign/payload bits"))
  }

  it should "register only a complete reciprocal encoder and decoder pair" in {
    supported.foreach { format =>
      val encoder = FramedFloatingSortableKeyContracts.encoder(format, lanes = 4)
      val decoder = FramedFloatingSortableKeyContracts.decoder(format, lanes = 4)
      val complete = ModuleRegistry.build(Seq(
        RegistryEntry(encoder),
        RegistryEntry(decoder)
      ))
      assert(complete.isRight, complete.left.toOption.toString)

      val missing = ModuleRegistry.build(Seq(RegistryEntry(encoder)))
      assert(missing.isLeft)
      assert(missing.left.toOption.get.exists(_.code == "missing-inverse"))

      val nonreciprocal = ModuleRegistry.build(Seq(
        RegistryEntry(encoder),
        RegistryEntry(decoder.copy(inverse = None))
      ))
      assert(nonreciprocal.isLeft)
      assert(nonreciprocal.left.toOption.get.exists(
        _.code == "nonreciprocal-inverse"))
    }
  }

  it should "connect only matching formats, lanes, and framed envelopes" in {
    val binary16Encoder = FramedFloatingSortableKeyContracts.encoder(
      ScalarFormat.binary16, lanes = 4)
    val binary16Decoder = FramedFloatingSortableKeyContracts.decoder(
      ScalarFormat.binary16, lanes = 4)
    val bfloat16Decoder = FramedFloatingSortableKeyContracts.decoder(
      ScalarFormat.BFloat16, lanes = 4)
    val twoLaneDecoder = FramedFloatingSortableKeyContracts.decoder(
      ScalarFormat.binary16, lanes = 2)
    val bareDecoder = FloatingSortableKeyContracts.decoder(ScalarFormat.binary16)

    assert(TypeCompatibility.ports(
      output(binary16Encoder, "out"),
      input(binary16Decoder, "in")
    ) == TypeCompatibility.Direct)

    val crossFormat = TypeCompatibility.ports(
      output(binary16Encoder, "out"),
      input(bfloat16Decoder, "in")
    )
    assert(!crossFormat.directlyConnectable)
    assert(crossFormat.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(crossFormat.toString.contains("changes scalar meaning"))

    val crossLanes = TypeCompatibility.ports(
      output(binary16Encoder, "out"),
      input(twoLaneDecoder, "in")
    )
    assert(!crossLanes.directlyConnectable)
    assert(crossLanes.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(crossLanes.toString.contains("scalar lane adapter required: 4 to 2"))

    val bareEnvelope = TypeCompatibility.ports(
      output(binary16Encoder, "out"),
      input(bareDecoder, "in")
    )
    assert(!bareEnvelope.directlyConnectable)
    assert(bareEnvelope.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(bareEnvelope.toString.contains(
      "scalar-envelope adapter required: framed-sample-beat to bare-decoupled"))

    Seq(
      "cross-format" -> bfloat16Decoder,
      "cross-lanes" -> twoLaneDecoder,
      "bare-envelope" -> bareDecoder
    ).foreach { case (name, sink) =>
      val producer = entry(name + "-encoder", binary16Encoder)
      val consumer = entry(name + "-decoder", sink)
      val graph = ModuleInstanceGraph.build(
        ModuleIdentity.requireValid(
          "modularhwcomp.composition.invalid-framed-floating-key-" + name),
        Vector(producer, consumer),
        Vector(ModuleInstanceEdge(
          producer.identity, "out", consumer.identity, "in"))
      )
      assert(graph.isLeft)
      assert(graph.left.toOption.get.exists(_.code == "invalid-edge"))
    }
  }

  it should "build the exact two-node framed round trip for every supported format" in {
    supported.foreach { format =>
      Seq(1, 4).foreach { lanes =>
        val graph = requireGraph(
          FramedFloatingSortableKeyInstanceGraphs.roundTrip(format, lanes))
        val entries = graphEntries(graph)

        assert(graph.identity ==
          FramedFloatingSortableKeyInstanceGraphs.roundTripIdentity)
        assert(graph.nodeCount == 2)
        assert(graph.edgeCount == 1)
        assert(graph.nativeNodeCount == 2)
        assert(graph.legacyNodeCount == 0)
        assert(graph.isFullyNative)
        assert(entries.keySet == Set("encoder", "decoder"))
        assert(parameters(entries("encoder").contract) == Map(
          "format" -> format.canonicalName,
          "lanes" -> lanes.toString
        ))
        assert(parameters(entries("decoder").contract) ==
          parameters(entries("encoder").contract))
        assert(graph.edges.map(edge =>
          edge.producer.instanceKey + "." + edge.outputName + "->" +
            edge.consumer.instanceKey + "." + edge.inputName
        ) == Vector("encoder.out->decoder.in"))
        assert(TypeCompatibility.ports(
          output(entries("encoder").contract, "out"),
          input(entries("decoder").contract, "in")
        ) == TypeCompatibility.Direct)
      }
    }
  }

  it should "build the exact lane-one framed block spine without fabricating configuration" in {
    supported.foreach { format =>
      val maxBlockSize = 17
      val graph = requireGraph(
        FramedFloatingSortableKeyInstanceGraphs.blockSpine(
          format, maxBlockSize))
      val entries = graphEntries(graph)
      val key = expectedKeys(format)

      assert(graph.identity ==
        FramedFloatingSortableKeyInstanceGraphs.blockSpineIdentity)
      assert(graph.nodeCount == 5)
      assert(graph.edgeCount == 4)
      assert(graph.nativeNodeCount == 5)
      assert(graph.legacyNodeCount == 0)
      assert(graph.isFullyNative)
      assert(entries.keySet == Set(
        "encoder", "scheduler", "collector", "expander", "decoder"))
      assert(parameters(entries("encoder").contract) == Map(
        "format" -> format.canonicalName,
        "lanes" -> "1"
      ))
      assert(parameters(entries("decoder").contract) ==
        parameters(entries("encoder").contract))
      Seq("scheduler", "collector", "expander").foreach { name =>
        assert(parameters(entries(name).contract) == Map(
          "format" -> key.canonicalName,
          "max-block-size" -> maxBlockSize.toString
        ))
      }
      assert(input(entries("scheduler").contract, "cfg").semantics.role ==
        PortRole.Configuration)
      assert(!graph.edges.exists(edge =>
        edge.consumer.instanceKey == "scheduler" && edge.inputName == "cfg"))
      assert(graph.edges.map(edge =>
        edge.producer.instanceKey + "." + edge.outputName + "->" +
          edge.consumer.instanceKey + "." + edge.inputName
      ) == Vector(
        "encoder.out->scheduler.in",
        "scheduler.out->collector.in",
        "collector.out->expander.in",
        "expander.out->decoder.in"
      ))
      graph.edges.foreach { edge =>
        val producer = entries(edge.producer.instanceKey).contract
        val consumer = entries(edge.consumer.instanceKey).contract
        assert(TypeCompatibility.ports(
          output(producer, edge.outputName),
          input(consumer, edge.inputName)
        ) == TypeCompatibility.Direct)
      }
    }
  }

  it should "reject unsupported formats, nulls, nonpositive lanes, and block capacities" in {
    val invalidFormats = Vector[ScalarFormat](
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.binary64,
      ScalarFormat.IeeeBinary(6, 9),
      ScalarFormat.Fixed(16, 8, signed = true)
    )

    invalidFormats.foreach { format =>
      intercept[IllegalArgumentException] {
        FramedFloatingSortableKeyContracts.encoder(format, lanes = 1)
      }
      intercept[IllegalArgumentException] {
        FramedFloatingSortableKeyContracts.decoder(format, lanes = 1)
      }
      intercept[IllegalArgumentException] {
        FramedFloatingSortableKeyInstanceGraphs.roundTrip(format, lanes = 1)
      }
      intercept[IllegalArgumentException] {
        FramedFloatingSortableKeyInstanceGraphs.blockSpine(
          format, maxBlockSize = 16)
      }
    }

    intercept[IllegalArgumentException] {
      FramedFloatingSortableKeyContracts.encoder(null, lanes = 1)
    }
    intercept[IllegalArgumentException] {
      FramedFloatingSortableKeyContracts.decoder(null, lanes = 1)
    }
    intercept[IllegalArgumentException] {
      FramedFloatingSortableKeyInstanceGraphs.roundTrip(null, lanes = 1)
    }
    intercept[IllegalArgumentException] {
      FramedFloatingSortableKeyInstanceGraphs.blockSpine(
        null, maxBlockSize = 16)
    }

    Seq(0, -1).foreach { lanes =>
      intercept[IllegalArgumentException] {
        FramedFloatingSortableKeyContracts.encoder(
          ScalarFormat.binary16, lanes)
      }
      intercept[IllegalArgumentException] {
        FramedFloatingSortableKeyContracts.decoder(
          ScalarFormat.binary16, lanes)
      }
      intercept[IllegalArgumentException] {
        FramedFloatingSortableKeyInstanceGraphs.roundTrip(
          ScalarFormat.binary16, lanes)
      }
    }

    Seq(0, -1).foreach { maxBlockSize =>
      intercept[IllegalArgumentException] {
        FramedFloatingSortableKeyInstanceGraphs.blockSpine(
          ScalarFormat.binary16, maxBlockSize)
      }
    }
  }
}
