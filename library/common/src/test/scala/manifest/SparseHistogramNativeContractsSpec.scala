/*
 * ReMoZ | manifest | SparseHistogramNativeContractsSpec
 *
 * - Match every physical configuration, symbol, and record field.
 * - Share one semantic record while retaining distinct instances.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  EntropySymbolBeat,
  SparseSymbolHistogramConfig,
  SparseSymbolHistogramRecord
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks shared sparse-record semantics and architecture-specific behavior. */
class SparseHistogramNativeContractsSpec extends AnyFlatSpec {
  behavior of "native sparse-histogram contracts"

  private def input(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.inputs.find(_.name == name).getOrElse(
    fail(contract.identity.toString + " has no input named " + name)
  )

  private def output(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.outputs.find(_.name == name).getOrElse(
    fail(contract.identity.toString + " has no output named " + name)
  )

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

  it should "match every physical configuration, symbol, and record field" in {
    val iterative = SparseHistogramContracts.iterative(
      symbolBits = 8,
      maxFrameSymbols = 64,
      maxEntries = 16,
      frameIdBits = 12
    )
    val pipelined = SparseHistogramContracts.pipelined(
      symbolBits = 8,
      maxFrameSymbols = 64,
      maxEntries = 16,
      frameIdBits = 12,
      useOneHotMatchCommit = true
    )
    val grouped = SparseHistogramContracts.grouped(
      symbolBits = 8,
      maxFrameSymbols = 64,
      maxEntries = 16,
      groupSize = 4,
      frameIdBits = 12
    )
    val rtlCfg = new SparseSymbolHistogramConfig(8, 64, 16, 12)
    val rtlIn = new EntropySymbolBeat(8)
    val rtlOut = new SparseSymbolHistogramRecord(8, 64, 16, 12)

    assert(rtlCfg.elements.keySet == Set("frameId", "symbolCount"))
    assert(rtlCfg.frameId.getWidth == 12)
    assert(rtlCfg.symbolCount.getWidth == 7)
    assert(rtlIn.elements.keySet == Set("symbol", "frameStart", "frameEnd"))
    assert(rtlIn.symbol.getWidth == 8)
    assert(rtlOut.elements.keySet ==
      Set("frameId", "symbolCount", "entryCount", "entries"))
    assert(rtlOut.frameId.getWidth == 12)
    assert(rtlOut.symbolCount.getWidth == 7)
    assert(rtlOut.entryCount.getWidth == 5)
    assert(rtlOut.entries.length == 16)
    assert(rtlOut.entries.head.symbol.getWidth == 8)
    assert(rtlOut.entries.head.frequency.getWidth == 7)

    val cfg = SparseHistogramContracts.config(64, 12)
    val symbols = MsbHuffmanContracts.entropySymbolFrame(8, 64)
    val histogram = SparseHuffmanArtifactContracts.sparseHistogram(
      8,
      64,
      16,
      12,
      SparseHuffmanArtifactContracts.uncheckedHistogram
    )
    Vector(iterative, pipelined, grouped).foreach { contract =>
      assert(contract.inputs.map(_.name) == Vector("cfg", "in"))
      assert(contract.outputs.map(_.name) == Vector("out", "error"))
      assert(input(contract, "cfg").payload == cfg)
      assert(input(contract, "in").payload == symbols)
      assert(output(contract, "out").payload == histogram)
    }

    assert(cfg.parameters.map(binding =>
      binding.name -> binding.value).toMap == Map(
      "frame-id-bits" -> "12",
      "max-frame-symbols" -> "64",
      "symbol-count-bits" -> "7"
    ))
    assert(!cfg.parameters.exists(binding =>
      binding.name == "symbol-bits" || binding.name == "max-entries"))
  }

  it should "share one semantic record while retaining distinct instances" in {
    val iterative = SparseHistogramContracts.iterative(16, 4096, 128)
    val binary = SparseHistogramContracts.pipelined(16, 4096, 128)
    val oneHot = SparseHistogramContracts.pipelined(
      16, 4096, 128, useOneHotMatchCommit = true)
    val grouped = SparseHistogramContracts.grouped(16, 4096, 128, 8)

    assert(iterative.identity != binary.identity)
    assert(grouped.identity != iterative.identity)
    assert(grouped.identity != binary.identity)
    assert(output(iterative, "out").payload == output(binary, "out").payload)
    assert(output(iterative, "out").payload == output(grouped, "out").payload)
    assert(input(iterative, "cfg").payload == input(binary, "cfg").payload)
    assert(input(iterative, "cfg").payload == input(grouped, "cfg").payload)
    assert(input(iterative, "in").payload == input(binary, "in").payload)
    assert(input(iterative, "in").payload == input(grouped, "in").payload)
    assert(TypeCompatibility.ports(
      output(iterative, "out"),
      SparseHuffmanArtifactContracts
        .histogramRecordValidator(16, 4096, 128).inputs.head
    ) == TypeCompatibility.Direct)

    assert(parameters(iterative) == Map(
      "frame-id-bits" -> "16",
      "max-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "symbol-bits" -> "16"
    ))
    assert(parameters(binary) == Map(
      "frame-id-bits" -> "16",
      "max-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "symbol-bits" -> "16",
      "use-one-hot-match-commit" -> "false"
    ))
    assert(parameters(oneHot)("use-one-hot-match-commit") == "true")
    assert(parameters(grouped) == Map(
      "frame-id-bits" -> "16",
      "group-size" -> "8",
      "max-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "symbol-bits" -> "16"
    ))
    assert(ModuleInstanceIdentity.requireForContract("binary", binary)
      .parameterSet !=
      ModuleInstanceIdentity.requireForContract("one-hot", oneHot)
        .parameterSet)
    assert(output(binary, "out").payload == output(oneHot, "out").payload)
  }

  it should "declare frame semantics, exactness, and no inverse" in {
    val iterative = SparseHistogramContracts.iterative(8, 64, 16, 12)
    val pipelined = SparseHistogramContracts.pipelined(8, 64, 16, 12)
    val grouped = SparseHistogramContracts.grouped(8, 64, 16, 4, 12)
    val cfgSemantics = PortSemantics(
      PortRole.Configuration,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Configuration,
      OrderingSemantics.InOrder
    )
    val dataSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )
    val errorSemantics = PortSemantics(
      PortRole.Status,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )

    Vector(iterative, pipelined, grouped).foreach { contract =>
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.inverse.isEmpty)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
      assert(input(contract, "cfg").semantics == cfgSemantics)
      assert(input(contract, "in").semantics == dataSemantics)
      assert(output(contract, "out").semantics == dataSemantics)
      assert(output(contract, "error").semantics == errorSemantics)
      assert(output(contract, "error").payload ==
        PayloadType.Record("modularhwcomp.record.stream-status"))
      assert(CategoryContractPolicy.validate(contract).isEmpty)
      assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)
    }
  }

  it should "state the different reservation and error timing precisely" in {
    val iterative = SparseHistogramContracts.iterative(8, 64, 16, 12)
    val pipelined = SparseHistogramContracts.pipelined(8, 64, 16, 12)
    val grouped = SparseHistogramContracts.grouped(8, 64, 16, 4, 12)

    assert(input(iterative, "cfg").description.contains(
      "exact 16-cycle lane clear"))
    assert(input(iterative, "cfg").description.contains("no timeout"))
    assert(input(iterative, "in").description.contains("data-dependent"))
    assert(output(iterative, "out").description.contains(
      "source sequence order is intentionally lost"))
    assert(output(iterative, "error").description.contains("registered"))
    assert(output(iterative, "error").description.contains(
      "configuration may be accepted during the pulse"))

    assert(input(pipelined, "cfg").description.contains("clear atomically"))
    assert(input(pipelined, "in").description.contains(
      "exact unstalled initiation interval of two"))
    assert(input(pipelined, "in").description.contains(
      "one-hot commit modes"))
    assert(output(pipelined, "out").description.contains(
      "cannot accept a new configuration on the same edge"))
    assert(output(pipelined, "error").description.contains("same-transfer"))
    assert(output(pipelined, "error").description.contains(
      "capacity has priority"))
    assert(output(pipelined, "error").description.contains(
      "cfg reopens next cycle"))

    assert(input(grouped, "cfg").description.contains(
      "without a multi-cycle lane clear"))
    assert(input(grouped, "in").description.contains(
      "first 4 lanes are searched on acceptance"))
    assert(input(grouped, "in").description.contains("data-dependent"))
    assert(output(grouped, "out").description.contains("canonical zero"))
    assert(output(grouped, "error").description.contains("registered"))
    assert(output(grouped, "error").description.contains("group scan"))
  }

  it should "reject unsafe capacities and incompatible record bounds" in {
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.iterative(0, 8, 4)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.iterative(2, 8, 5)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.pipelined(8, 0, 1)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.pipelined(8, 8, 0)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.pipelined(8, 8, 9)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.iterative(
        8, Int.MaxValue, 1)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.iterative(8, 8, 4, frameIdBits = 0)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.grouped(8, 8, 4, groupSize = 1)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.grouped(8, 16, 8, groupSize = 3)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.grouped(8, 16, 8, groupSize = 8)
    }
    assertThrows[IllegalArgumentException] {
      SparseHistogramContracts.grouped(8, 18, 9, groupSize = 4)
    }

    val base = output(
      SparseHistogramContracts.iterative(8, 64, 16, 12), "out").payload
    val otherEntries = output(
      SparseHistogramContracts.iterative(8, 64, 8, 12), "out").payload
    val otherSymbols = output(
      SparseHistogramContracts.iterative(9, 64, 16, 12), "out").payload
    val otherFrame = output(
      SparseHistogramContracts.iterative(8, 32, 16, 12), "out").payload

    Vector(otherEntries, otherSymbols, otherFrame).foreach { candidate =>
      assert(TypeCompatibility.payload(base, candidate)
        .isInstanceOf[TypeCompatibility.Incompatible])
    }
  }

  it should "build only four-node checked forward artifact spines" in {
    val iterative = requireGraph(
      SparseHistogramInstanceGraphs.iterativeValidatedArtifactSpine(
        8, 64, 16, 15, 12))
    val pipelined = requireGraph(
      SparseHistogramInstanceGraphs.pipelinedValidatedArtifactSpine(
        8, 64, 16, 15, 12, useOneHotMatchCommit = true))
    val grouped = requireGraph(
      SparseHistogramInstanceGraphs.groupedValidatedArtifactSpine(
        8, 64, 16, 15, groupSize = 4, frameIdBits = 12))

    Vector(
      iterative -> SparseHistogramInstanceGraphs
        .iterativeValidatedArtifactSpineIdentity,
      pipelined -> SparseHistogramInstanceGraphs
        .pipelinedValidatedArtifactSpineIdentity,
      grouped -> SparseHistogramInstanceGraphs
        .groupedValidatedArtifactSpineIdentity
    ).foreach { case (graph, identity) =>
      val entries = graphEntries(graph)
      assert(graph.identity == identity)
      assert(graph.nodeCount == 4)
      assert(graph.edgeCount == 3)
      assert(graph.nativeNodeCount == 4)
      assert(graph.isFullyNative)
      assert(entries.keySet == Set(
        "histogram",
        "histogram-validator",
        "tree-builder",
        "codebook-builder"
      ))
      assert(graph.edges.map(edge =>
        edge.producer.instanceKey + "." + edge.outputName + "->" +
          edge.consumer.instanceKey + "." + edge.inputName) == Vector(
        "histogram.out->histogram-validator.in",
        "histogram-validator.out->tree-builder.in",
        "tree-builder.out->codebook-builder.in"
      ))
      assert(graph.edges.forall(edge =>
        edge.outputName == "out" && edge.inputName == "in"))
      assert(!graph.edges.exists(edge =>
        edge.outputName == "error" || edge.inputName == "cfg"))
    }

    assert(graphEntries(iterative)("histogram").contract.identity ==
      SparseHistogramContracts.iterativeIdentity)
    assert(graphEntries(pipelined)("histogram").contract.identity ==
      SparseHistogramContracts.pipelinedIdentity)
    assert(graphEntries(grouped)("histogram").contract.identity ==
      SparseHistogramContracts.groupedIdentity)
    assert(parameters(graphEntries(pipelined)("histogram").contract)(
      "use-one-hot-match-commit") == "true")
    assert(parameters(graphEntries(grouped)("histogram").contract)(
      "group-size") == "4")
  }
}
