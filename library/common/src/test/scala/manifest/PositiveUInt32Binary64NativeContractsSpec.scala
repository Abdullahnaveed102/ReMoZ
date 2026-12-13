/*
 * ReMoZ | manifest | PositiveUInt32Binary64NativeContractsSpec
 *
 * - Use physically truthful plain combinational scalar payloads.
 * - Lock combinational data and status semantics without a stall protocol.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the checked, restricted-domain UInt32/binary64 adapter contracts. */
class PositiveUInt32Binary64NativeContractsSpec extends AnyFlatSpec {
  behavior of "native positive UInt32/binary64 conversion contracts"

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

  it should "use physically truthful plain combinational scalar payloads" in {
    val encoder = PositiveUInt32Binary64Contracts.uint32ToBinary64
    val decoder = PositiveUInt32Binary64Contracts.binary64ToUInt32
    val uint32 = PayloadType.Scalar(
      ScalarFormat.UInt(32),
      envelope = ScalarEnvelope.BareCombinational
    )
    val binary64 = PayloadType.Scalar(
      ScalarFormat.binary64,
      envelope = ScalarEnvelope.BareCombinational
    )

    assert(PositiveUInt32Binary64Contracts.uint32Payload == uint32)
    assert(PositiveUInt32Binary64Contracts.binary64Payload == binary64)
    assert(input(encoder, "in").payload == uint32)
    assert(output(encoder, "out").payload == binary64)
    assert(input(decoder, "in").payload == binary64)
    assert(output(decoder, "out").payload == uint32)
    assert(TypeCompatibility.ports(
      output(encoder, "out"), input(decoder, "in")) ==
      TypeCompatibility.Direct)

    val decoupledBinary64 = PayloadType.Scalar(
      ScalarFormat.binary64,
      envelope = ScalarEnvelope.BareDecoupled
    )
    assert(TypeCompatibility.payload(binary64, decoupledBinary64)
      .isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(TypeCompatibility.payload(
      binary64,
      PayloadType.Scalar(
        ScalarFormat.binary32,
        envelope = ScalarEnvelope.BareCombinational
      )
    ).isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
  }

  it should "lock combinational data and status semantics without a stall protocol" in {
    val contracts = Vector(
      PositiveUInt32Binary64Contracts.uint32ToBinary64,
      PositiveUInt32Binary64Contracts.binary64ToUInt32
    )
    val validPayload = PayloadType.Record(
      PositiveUInt32Binary64Contracts.conversionValidSchema)

    contracts.foreach { contract =>
      assert(contract.inputs.map(_.name) == Vector("in"))
      assert(contract.outputs.map(_.name) == Vector("out", "valid"))
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
      assert(contract.stateScope == StateScope.Stateless)
      assert(contract.stallBehavior == StallBehavior.FullyStallable)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.elaborationParameters.isEmpty)
      assert(contract.legacy.isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}")

      Vector(input(contract, "in"), output(contract, "out")).foreach { port =>
        assert(port.semantics.role == PortRole.Data)
        assert(port.semantics.transfer == TransferProtocol.Combinational)
        assert(port.semantics.boundary == BoundarySemantics.Beat)
        assert(port.semantics.ordering == OrderingSemantics.InOrder)
        assert(!port.semantics.optional)
      }
      val valid = output(contract, "valid")
      assert(valid.payload == validPayload)
      assert(valid.semantics.role == PortRole.Status)
      assert(valid.semantics.transfer == TransferProtocol.Combinational)
      assert(valid.semantics.boundary == BoundarySemantics.Beat)
      assert(valid.semantics.ordering == OrderingSemantics.InOrder)
      assert(!valid.semantics.optional)

      val allDescriptions = contract.ports.map(_.description.toLowerCase)
        .mkString(" ")
      assert(allDescriptions.contains("no ready/valid handshake"))
      assert(allDescriptions.contains("stall"))
      assert(allDescriptions.contains("same-cycle"))
      assert(allDescriptions.contains("not a pulse") ||
        allDescriptions.contains("without a pulse"))
      assert(allDescriptions.contains("recovery sequence"))
    }
  }

  it should "make exactness and invalid substitutions explicitly conditional" in {
    val encoder = PositiveUInt32Binary64Contracts.uint32ToBinary64
    val decoder = PositiveUInt32Binary64Contracts.binary64ToUInt32
    val encoderInput = input(encoder, "in").description.toLowerCase
    val encoderOutput = output(encoder, "out").description.toLowerCase
    val encoderValid = output(encoder, "valid").description.toLowerCase
    val decoderInput = input(decoder, "in").description.toLowerCase
    val decoderOutput = output(decoder, "out").description.toLowerCase
    val decoderValid = output(decoder, "valid").description.toLowerCase

    assert(encoderInput.contains("zero is the sole rejected input"))
    assert(encoderInput.contains("1 through 0xffffffff"))
    assert(encoderOutput.contains("without rounding only when valid is high"))
    assert(encoderOutput.contains("input zero"))
    assert(encoderOutput.contains("raw output is +1.0"))
    assert(encoderOutput.contains("must never be consumed"))
    assert(encoderValid.contains("high exactly when"))
    assert(encoderValid.contains("not a pulse"))

    assert(decoderInput.contains("only exact positive integers"))
    assert(decoderInput.contains("1 through 0xffffffff"))
    assert(decoderOutput.contains("exact only when valid is high"))
    assert(decoderOutput.contains("binary64 1.5"))
    assert(decoderOutput.contains("raw candidate 1"))
    assert(decoderOutput.contains("must never be consumed or re-encoded"))
    Seq(
      "zero", "negative values", "fractions", "subnormals",
      "2^32", "infinities", "nans"
    ).foreach(term => assert(decoderValid.contains(term), term))

    assert(encoder.inverse.contains(decoder.identity))
    assert(decoder.inverse.contains(encoder.identity))
  }

  it should "assign canonical parameterless identities to both checked converters" in {
    val encoderA = entry(
      "encoder-a", PositiveUInt32Binary64Contracts.uint32ToBinary64)
    val encoderB = entry(
      "encoder-b", PositiveUInt32Binary64Contracts.uint32ToBinary64)
    val decoder = entry(
      "decoder", PositiveUInt32Binary64Contracts.binary64ToUInt32)

    Vector(encoderA, encoderB, decoder).foreach { item =>
      assert(item.identity.parameterSet.value == "none")
      assert(item.identity.parameterSet.bindings.isEmpty)
      assert(item.contract.elaborationParameters.isEmpty)
    }
    assert(encoderA.identity.module == encoderB.identity.module)
    assert(encoderA.identity != encoderB.identity)
    assert(encoderA.identity.module != decoder.identity.module)
  }

  it should "register the reciprocal types and direct restricted data edge" in {
    val encoder = PositiveUInt32Binary64Contracts.uint32ToBinary64
    val decoder = PositiveUInt32Binary64Contracts.binary64ToUInt32
    val registry = ModuleRegistry.build(Seq(
      RegistryEntry(encoder),
      RegistryEntry(decoder)
    )).fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

    assert(registry.connect(
      encoder.identity, "out", decoder.identity, "in").isRight)
    assert(registry.connect(
      decoder.identity, "out", encoder.identity, "in").isRight)
    assert(registry.connect(
      encoder.identity, "valid", decoder.identity, "in").isLeft)
  }

  it should "build only the forward externally qualified restricted-domain graph" in {
    val graph = requireGraph(
      PositiveUInt32Binary64InstanceGraphs.restrictedPositiveDomainPath)
    val entries = graph.registry.identities.flatMap(graph.registry.entry)
      .map(item => item.identity.instanceKey -> item).toMap
    val requirement =
      PositiveUInt32Binary64InstanceGraphs.externalValidityRequirement.toLowerCase

    assert(graph.identity ==
      PositiveUInt32Binary64InstanceGraphs.restrictedPositiveDomainIdentity)
    assert(graph.identity.value.contains("restricted-domain"))
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(entries.keySet == Set(
      "uint32-to-binary64", "binary64-to-uint32"))

    val edge = graph.edges.head
    assert(edge.producer.instanceKey == "uint32-to-binary64")
    assert(edge.outputName == "out")
    assert(edge.consumer.instanceKey == "binary64-to-uint32")
    assert(edge.inputName == "in")
    assert(!graph.edges.exists(edge =>
      edge.outputName == "valid" || edge.inputName == "valid"))
    assert(!graph.edges.exists(edge =>
      edge.producer.instanceKey == "binary64-to-uint32" &&
        edge.consumer.instanceKey == "uint32-to-binary64"))

    assert(requirement.contains("only uint32 values 1 through 0xffffffff"))
    assert(requirement.contains("encoder.valid is high"))
    assert(requirement.contains("decoder.valid is high"))
    assert(TypeCompatibility.ports(
      output(entries(edge.producer.instanceKey).contract, edge.outputName),
      input(entries(edge.consumer.instanceKey).contract, edge.inputName)
    ) == TypeCompatibility.Direct)
  }
}
