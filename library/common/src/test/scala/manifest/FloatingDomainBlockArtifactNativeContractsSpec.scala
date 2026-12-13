/*
 * ReMoZ | manifest | FloatingDomainBlockArtifactNativeContractsSpec
 *
 * - Declare every physical ownership, addressed-service, and status port.
 * - Make capacity selection, raw availability, and full-tag ownership typed.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class FloatingDomainBlockArtifactNativeContractsSpec extends AnyFlatSpec {
  behavior of "native capacity-aware floating-domain block artifact contracts"

  private val Format = ScalarFormat.binary32
  private val MaxBlock = 64
  private val MaxSide = 16

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  private def bindings(payload: PayloadType): Map[String, String] = payload match {
    case PayloadType.Record(_, parameters) =>
      parameters.map(binding => binding.name -> binding.value).toMap
    case other => fail(s"expected record payload, found $other")
  }

  private def parameterMap(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding => binding.name -> binding.value).toMap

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

  private def edgeNames(graph: ModuleInstanceGraph): Vector[String] =
    graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}")

  it should "declare every physical ownership, addressed-service, and status port" in {
    val store = FloatingDomainBlockArtifactContracts.store(
      Format, MaxBlock, MaxSide, useExplicitBlockRam = true)
    val replay = FloatingDomainBlockArtifactContracts.replay(
      Format, MaxBlock, MaxSide)

    assert(store.identity == FloatingDomainBlockArtifactContracts.storeIdentity)
    assert(replay.identity == FloatingDomainBlockArtifactContracts.replayIdentity)
    assert(store.inputs.map(_.name) == Vector(
      "in", "dense_read", "side_read", "raw_read", "release"))
    assert(store.outputs.map(_.name) == Vector(
      "descriptor", "dense_out", "side_out", "raw_out", "error", "busy"))
    assert(replay.inputs.map(_.name) == Vector(
      "descriptor", "dense_in", "side_in", "raw_in"))
    assert(replay.outputs.map(_.name) == Vector(
      "dense_read", "side_read", "raw_read", "release", "out", "error", "busy"))

    assert(input(store, "in").payload == PayloadType.Block(Format, MaxBlock))
    assert(output(replay, "out").payload ==
      PayloadType.BlockSample(Format, MaxBlock))

    val reciprocalPorts = Vector(
      output(store, "descriptor") -> input(replay, "descriptor"),
      output(replay, "dense_read") -> input(store, "dense_read"),
      output(store, "dense_out") -> input(replay, "dense_in"),
      output(replay, "side_read") -> input(store, "side_read"),
      output(store, "side_out") -> input(replay, "side_in"),
      output(replay, "raw_read") -> input(store, "raw_read"),
      output(store, "raw_out") -> input(replay, "raw_in"),
      output(replay, "release") -> input(store, "release")
    )
    reciprocalPorts.foreach { case (producer, consumer) =>
      assert(producer.payload == consumer.payload)
      assert(producer.semantics == consumer.semantics)
      assert(TypeCompatibility.ports(producer, consumer) == TypeCompatibility.Direct)
    }

    val requestSemantics = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress)
    val responseSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.InOrder)
    Vector("dense_read", "side_read", "raw_read").foreach { name =>
      assert(input(store, name).semantics == requestSemantics)
      assert(output(replay, name).semantics == requestSemantics)
    }
    Vector("dense_out", "side_out", "raw_out").foreach { name =>
      assert(output(store, name).semantics == responseSemantics)
    }
    Vector("dense_in", "side_in", "raw_in").foreach { name =>
      assert(input(replay, name).semantics == responseSemantics)
    }
    Vector(store, replay).foreach { contract =>
      assert(output(contract, "error").semantics.transfer ==
        TransferProtocol.ValidPulse)
      assert(output(contract, "busy").semantics.transfer ==
        TransferProtocol.Combinational)
    }
  }

  it should "make capacity selection, raw availability, and full-tag ownership typed" in {
    val store = FloatingDomainBlockArtifactContracts.store(
      Format, MaxBlock, MaxSide)
    val replay = FloatingDomainBlockArtifactContracts.replay(
      Format, MaxBlock, MaxSide)
    val descriptor = output(store, "descriptor").payload
    val descriptorBindings = bindings(descriptor)

    assert(descriptor == input(replay, "descriptor").payload)
    assert(descriptorBindings("format") == "ieee-binary32")
    assert(descriptorBindings("max-block-size") == "64")
    assert(descriptorBindings("max-side-items") == "16")
    assert(descriptorBindings("bypass-count-bits") == "7")
    assert(descriptorBindings("selection") ==
      "compact-iff-bypass-count-fits-side-capacity")
    assert(descriptorBindings("compact-mode") ==
      "dense-map-plus-ordered-exact-side")
    assert(descriptorBindings("fallback-mode") ==
      "raw-only-capacity-exceeded")
    assert(descriptorBindings("ownership") ==
      "retained-until-exact-frame-and-block-release")

    assert(bindings(input(store, "dense_read").payload)("address-bits") == "6")
    assert(bindings(input(store, "side_read").payload)("address-bits") == "4")
    assert(bindings(input(store, "raw_read").payload)("address-bits") == "6")
    assert(bindings(output(store, "raw_out").payload)("position-bits") == "6")
    assert(bindings(input(store, "release").payload)("ownership-rule") ==
      "exact-live-frame-and-block")

    assert(output(store, "descriptor").description.contains("raw-only"))
    assert(output(store, "descriptor").description.contains("CapacityExceeded"))
    assert(input(store, "raw_read").description.contains("either mode"))
    assert(input(store, "release").description.contains("frameId and blockIndex"))
    assert(input(replay, "descriptor").description.contains(
      "bypassCount no greater than itemCount"))
    assert(output(replay, "out").description.contains("bit-identical"))
  }

  it should "claim exact stored bits rather than floating arithmetic or exact value" in {
    val store = FloatingDomainBlockArtifactContracts.store(
      Format, MaxBlock, MaxSide)
    val replay = FloatingDomainBlockArtifactContracts.replay(
      Format, MaxBlock, MaxSide)

    Vector(store, replay).foreach { contract =>
      assert(contract.schema.revision == SchemaRevision(1, 6))
      assert(contract.schema.capabilities.contains(
        ContractSchema.numericExactValueGuaranteeCapability))
      assert(contract.contractRevision == SchemaRevision(1, 0))
      assert(contract.category == ModuleCategory.StorageBuffering)
      assert(contract.stateScope == StateScope.Block)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty)

      val policy = contract.numericOperationPolicy.getOrElse(
        fail("missing exact stored-bit policy"))
      assert(policy.errorGuarantee == ErrorGuarantee.ExactBits)
      assert(policy.errorGuarantee != ErrorGuarantee.ExactValue)
      assert(policy.rounding == RoundingMode.Exact)
      assert(policy.nan == NaNPolicy.PreservePayload)
      assert(policy.infinity == InfinityPolicy.Preserve)
      assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
      assert(policy.signedZero == SignedZeroPolicy.PreserveDistinct)
      assert(policy.overflow == OverflowPolicy.NotApplicable)
      assert(policy.comparison == ComparisonPolicy.NotApplicable)
      assert(policy.intermediateFormat == Format)
    }

    assert(store.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(replay.interfaceProfile == InterfaceProfile.BlockTransform)
    assert(store.maxOutputPerInput.isEmpty)
    assert(replay.maxOutputPerInput.contains(MaxBlock))
    assert(store.inverse.contains(replay.identity))
    assert(replay.inverse.contains(store.identity))
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(store), RegistryEntry(replay))).isRight)

    val missing = ModuleRegistry.build(Seq(RegistryEntry(store)))
    assert(missing.isLeft)
    assert(missing.left.toOption.exists(_.exists(_.code == "missing-inverse")))
  }

  it should "bind supported formats, capacities, and implementation-only RAM choice" in {
    Vector(
      ScalarFormat.binary16,
      ScalarFormat.BFloat16,
      ScalarFormat.binary32
    ).foreach { format =>
      assert(FloatingDomainBlockArtifactContracts.store(
        format, 2, 2).ports.nonEmpty)
      assert(FloatingDomainBlockArtifactContracts.replay(
        format, 64, 16).ports.nonEmpty)
    }

    val inferred = FloatingDomainBlockArtifactContracts.store(
      Format, MaxBlock, MaxSide, useExplicitBlockRam = false)
    val explicit = FloatingDomainBlockArtifactContracts.store(
      Format, MaxBlock, MaxSide, useExplicitBlockRam = true)
    assert(parameterMap(inferred)("use-explicit-block-ram") == "false")
    assert(parameterMap(explicit)("use-explicit-block-ram") == "true")
    assert(parameterMap(inferred)("format") == "ieee-binary32")
    assert(parameterMap(inferred)("max-block-size") == "64")
    assert(parameterMap(inferred)("max-side-items") == "16")
    assert(!parameterMap(
      FloatingDomainBlockArtifactContracts.replay(
        Format, MaxBlock, MaxSide)).contains("use-explicit-block-ram"))

    assertThrows[IllegalArgumentException](
      FloatingDomainBlockArtifactContracts.store(ScalarFormat.UInt(32), 64, 16))
    assertThrows[IllegalArgumentException](
      FloatingDomainBlockArtifactContracts.replay(null, 64, 16))
    assertThrows[IllegalArgumentException](
      FloatingDomainBlockArtifactContracts.store(Format, 1, 1))
    assertThrows[IllegalArgumentException](
      FloatingDomainBlockArtifactContracts.store(Format, 65, 16))
    assertThrows[IllegalArgumentException](
      FloatingDomainBlockArtifactContracts.replay(Format, 64, 1))
    assertThrows[IllegalArgumentException](
      FloatingDomainBlockArtifactContracts.replay(Format, 8, 9))
  }

  it should "build the complete reciprocal addressed-service graph" in {
    val graph = requireGraph(
      FloatingDomainBlockArtifactInstanceGraphs.roundTrip(
        Format,
        MaxBlock,
        MaxSide,
        useExplicitBlockRam = true
      )
    )
    assert(graph.identity ==
      FloatingDomainBlockArtifactInstanceGraphs.roundTripIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 8)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey) == Vector("replay", "store"))
    assert(edgeNames(graph) == Vector(
      "store.descriptor->replay.descriptor",
      "replay.dense_read->store.dense_read",
      "store.dense_out->replay.dense_in",
      "replay.side_read->store.side_read",
      "store.side_out->replay.side_in",
      "replay.raw_read->store.raw_read",
      "store.raw_out->replay.raw_in",
      "replay.release->store.release"
    ))
  }

  it should "reject cross-format and cross-capacity service edges" in {
    val binary16Store = entry(
      "store",
      FloatingDomainBlockArtifactContracts.store(
        ScalarFormat.binary16, 64, 16))
    val bfloatReplay = entry(
      "replay",
      FloatingDomainBlockArtifactContracts.replay(
        ScalarFormat.BFloat16, 64, 16))
    val formatMismatch = ModuleInstanceGraph.build(
      FloatingDomainBlockArtifactInstanceGraphs.roundTripIdentity,
      Vector(binary16Store, bfloatReplay),
      Vector(ModuleInstanceEdge(
        binary16Store.identity,
        "descriptor",
        bfloatReplay.identity,
        "descriptor"
      ))
    )
    assert(formatMismatch.isLeft)
    assert(formatMismatch.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" && issue.message.contains("incompatible"))))

    val store = entry(
      "store",
      FloatingDomainBlockArtifactContracts.store(Format, 64, 16))
    val smallerReplay = entry(
      "replay",
      FloatingDomainBlockArtifactContracts.replay(Format, 32, 8))
    val capacityMismatch = ModuleInstanceGraph.build(
      FloatingDomainBlockArtifactInstanceGraphs.roundTripIdentity,
      Vector(store, smallerReplay),
      Vector(ModuleInstanceEdge(
        store.identity,
        "raw_out",
        smallerReplay.identity,
        "raw_in"
      ))
    )
    assert(capacityMismatch.isLeft)
    assert(capacityMismatch.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" && issue.message.contains("incompatible"))))
  }
}
