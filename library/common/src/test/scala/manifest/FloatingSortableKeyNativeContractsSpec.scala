/*
 * ReMoZ | manifest | FloatingSortableKeyNativeContractsSpec
 *
 * - Derive exact format-specific scalar and opaque-key payloads.
 * - Lock the physical ports, beat protocol, exactness, and policy boundary.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.FloatingSortableKey
import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native types and exact forward graph for sortable floating keys. */
class FloatingSortableKeyNativeContractsSpec extends AnyFlatSpec {
  behavior of "native floating sortable-key contracts"

  private val supported = Vector[ScalarFormat](
    ScalarFormat.binary16,
    ScalarFormat.BFloat16,
    ScalarFormat.binary32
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

  it should "derive exact format-specific scalar and opaque-key payloads" in {
    val expectedKeys = Map[ScalarFormat, ScalarFormat.Opaque](
      ScalarFormat.binary16 -> FloatingSortableKey.binary16KeyFormat,
      ScalarFormat.BFloat16 -> FloatingSortableKey.bfloat16KeyFormat,
      ScalarFormat.binary32 -> FloatingSortableKey.binary32KeyFormat
    )

    supported.foreach { format =>
      val encoder = FloatingSortableKeyContracts.encoder(format)
      val decoder = FloatingSortableKeyContracts.decoder(format)
      val key = expectedKeys(format)
      val sourcePayload = PayloadType.Scalar(
        format, lanes = 1, envelope = ScalarEnvelope.BareDecoupled)
      val keyPayload = PayloadType.Scalar(
        key, lanes = 1, envelope = ScalarEnvelope.BareDecoupled)

      assert(FloatingSortableKeyContracts.keyFormat(format) == key)
      assert(key.storageBits == format.storageBits)
      assert(!key.isNumeric)
      assert(input(encoder, "in").payload == sourcePayload)
      assert(output(encoder, "out").payload == keyPayload)
      assert(input(decoder, "in").payload == keyPayload)
      assert(output(decoder, "out").payload == sourcePayload)
      assert(parameters(encoder) == Map("format" -> format.canonicalName))
      assert(parameters(decoder) == parameters(encoder))
    }
  }

  it should "lock the physical ports, beat protocol, exactness, and policy boundary" in {
    val beatData = PortSemantics(
      role = PortRole.Data,
      transfer = TransferProtocol.ReadyValid,
      boundary = BoundarySemantics.Beat,
      ordering = OrderingSemantics.InOrder
    )

    supported.foreach { format =>
      val encoder = FloatingSortableKeyContracts.encoder(format)
      val decoder = FloatingSortableKeyContracts.decoder(format)

      assert(encoder.identity.value ==
        "modularhwcomp.generic.adapter.floating-sortable-key-encoder")
      assert(decoder.identity.value ==
        "modularhwcomp.generic.adapter.floating-sortable-key-decoder")
      assert(encoder.contractRevision == SchemaRevision(1, 0))
      assert(decoder.contractRevision == SchemaRevision(1, 0))
      assert(encoder.inputs.map(_.name) == Vector("in"))
      assert(encoder.outputs.map(_.name) == Vector("out"))
      assert(decoder.inputs.map(_.name) == Vector("in"))
      assert(decoder.outputs.map(_.name) == Vector("out"))

      Vector(encoder, decoder).foreach { contract =>
        assert(contract.category == ModuleCategory.InterfaceAdapter)
        assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
        assert(contract.stateScope == StateScope.Stateless)
        assert(contract.stallBehavior == StallBehavior.FullyStallable)
        assert(contract.correctness == CorrectnessClass.Exact)
        assert(contract.maxOutputPerInput.contains(1))
        assert(contract.reuseScope == ReuseScope.GenericPrimitive)
        assert(contract.legacy.isEmpty)
        assert(contract.numericOperationPolicy.isEmpty)
        assert(input(contract, "in").semantics == beatData)
        assert(output(contract, "out").semantics == beatData)
        assert(CategoryContractPolicy.validate(contract).isEmpty,
          contract.identity.toString + ": " +
            CategoryContractPolicy.validate(contract).mkString(", "))
      }

      assert(encoder.inverse.contains(
        FloatingSortableKeyContracts.decoderIdentity))
      assert(decoder.inverse.contains(
        FloatingSortableKeyContracts.encoderIdentity))
      assert(ModuleRegistry.build(Seq(
        RegistryEntry(encoder),
        RegistryEntry(decoder)
      )).isRight)
    }
  }

  it should "state the exact guarantee without inventing floating-point semantics" in {
    supported.foreach { format =>
      val encoder = FloatingSortableKeyContracts.encoder(format)
      val decoder = FloatingSortableKeyContracts.decoder(format)
      val encoderIn = input(encoder, "in").description.toLowerCase
      val encoderOut = output(encoder, "out").description.toLowerCase
      val decoderOut = output(decoder, "out").description.toLowerCase

      Vector("finite", "signed-zero", "subnormal", "infinity", "nan").foreach {
        term => assert(encoderIn.contains(term), term + ": " + encoderIn)
      }
      Vector(
        "exact all-pattern bijection",
        "monotonic for finite numeric values",
        "distinct adjacent keys",
        "nan",
        "reconstruct exactly",
        "no nan ordering",
        "ieee totalorder",
        "floating-point arithmetic claim"
      ).foreach { term =>
        assert(encoderOut.contains(term), term + ": " + encoderOut)
      }
      Vector(
        "exact reconstruction",
        "nan sign/payload bits",
        "distinct signed zeros",
        "no arithmetic",
        "no nan ordering",
        "ieee totalorder"
      ).foreach { term =>
        assert(decoderOut.contains(term), term + ": " + decoderOut)
      }
    }
  }

  it should "make matching keys direct and equal-width cross-format keys nonconnectable" in {
    val binary16Encoder =
      FloatingSortableKeyContracts.encoder(ScalarFormat.binary16)
    val binary16Decoder =
      FloatingSortableKeyContracts.decoder(ScalarFormat.binary16)
    val bfloat16Encoder =
      FloatingSortableKeyContracts.encoder(ScalarFormat.BFloat16)
    val bfloat16Decoder =
      FloatingSortableKeyContracts.decoder(ScalarFormat.BFloat16)

    assert(TypeCompatibility.ports(
      output(binary16Encoder, "out"),
      input(binary16Decoder, "in")
    ) == TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(bfloat16Encoder, "out"),
      input(bfloat16Decoder, "in")
    ) == TypeCompatibility.Direct)

    val binaryToBfloat = TypeCompatibility.ports(
      output(binary16Encoder, "out"),
      input(bfloat16Decoder, "in")
    )
    val bfloatToBinary = TypeCompatibility.ports(
      output(bfloat16Encoder, "out"),
      input(binary16Decoder, "in")
    )
    assert(!binaryToBfloat.directlyConnectable)
    assert(!bfloatToBinary.directlyConnectable)
    assert(binaryToBfloat.isInstanceOf[
      TypeCompatibility.ExplicitAdapterRequired])
    assert(bfloatToBinary.isInstanceOf[
      TypeCompatibility.ExplicitAdapterRequired])

    val binary16Entry = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "binary16-encoder", binary16Encoder),
      binary16Encoder
    )
    val bfloat16Entry = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(
        "bfloat16-decoder", bfloat16Decoder),
      bfloat16Decoder
    )
    val crossGraph = ModuleInstanceGraph.build(
      ModuleIdentity.requireValid(
        "modularhwcomp.composition.invalid-cross-floating-key"),
      Vector(binary16Entry, bfloat16Entry),
      Vector(ModuleInstanceEdge(
        binary16Entry.identity,
        "out",
        bfloat16Entry.identity,
        "in"
      ))
    )
    assert(crossGraph.isLeft)
    assert(crossGraph.left.toOption.get.exists(_.code == "invalid-edge"))
  }

  it should "build only the exact two-node forward round trip" in {
    supported.foreach { format =>
      val graph = requireGraph(
        FloatingSortableKeyInstanceGraphs.roundTrip(format))
      val entries = graphEntries(graph)

      assert(graph.identity ==
        FloatingSortableKeyInstanceGraphs.roundTripIdentity)
      assert(graph.nodeCount == 2)
      assert(graph.edgeCount == 1)
      assert(graph.nativeNodeCount == 2)
      assert(graph.legacyNodeCount == 0)
      assert(graph.isFullyNative)
      assert(entries.keySet == Set("encoder", "decoder"))
      assert(parameters(entries("encoder").contract) ==
        Map("format" -> format.canonicalName))
      assert(parameters(entries("decoder").contract) ==
        parameters(entries("encoder").contract))
      assert(graph.edges.map(edge =>
        s"${edge.producer.instanceKey}.${edge.outputName}->" +
          s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
        "encoder.out->decoder.in"
      ))
      assert(!graph.edges.exists(edge =>
        edge.producer.instanceKey == "decoder" &&
          edge.consumer.instanceKey == "encoder"))
      assert(TypeCompatibility.ports(
        output(entries("encoder").contract, "out"),
        input(entries("decoder").contract, "in")
      ) == TypeCompatibility.Direct)
    }
  }

  it should "reject every format outside the exact supported set" in {
    val invalid = Vector[ScalarFormat](
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.binary64,
      ScalarFormat.IeeeBinary(6, 9),
      ScalarFormat.Fixed(16, 8, signed = true)
    )

    invalid.foreach { format =>
      assert(FloatingSortableKey.parameters(format).isLeft)
      intercept[IllegalArgumentException] {
        FloatingSortableKeyContracts.encoder(format)
      }
      intercept[IllegalArgumentException] {
        FloatingSortableKeyContracts.decoder(format)
      }
      intercept[IllegalArgumentException] {
        FloatingSortableKeyInstanceGraphs.roundTrip(format)
      }
    }

    assert(FloatingSortableKey.parameters(null).isLeft)
    intercept[IllegalArgumentException] {
      FloatingSortableKeyContracts.encoder(null)
    }
    intercept[IllegalArgumentException] {
      FloatingSortableKeyContracts.decoder(null)
    }
    intercept[IllegalArgumentException] {
      FloatingSortableKeyInstanceGraphs.roundTrip(null)
    }
  }
}
