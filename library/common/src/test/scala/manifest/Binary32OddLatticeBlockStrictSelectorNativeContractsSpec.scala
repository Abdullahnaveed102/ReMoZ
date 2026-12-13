/*
 * ReMoZ | manifest | Binary32OddLatticeBlockStrictSelectorNativeContractsSpec
 *
 * - Match every physical ownership decision field and width.
 * - Publish one deterministic schema-1.7 protocol contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.Binary32OddLatticeBlockSelectionResult
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the independent-owner BOL1 strict-selection boundary and graph. */
class Binary32OddLatticeBlockStrictSelectorNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native binary32 odd-lattice BOL1 strict-selector contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "match every physical ownership decision field and width" in {
    val result = new Binary32OddLatticeBlockSelectionResult(MaxBlockSize)
    assert(result.elements.keys.toVector == Vector(
      "selectedBlockByteCount", "candidateBlockByteCount",
      "rawBlockByteCount", "bypassByteCount", "codeByteCount",
      "codeBitCount", "bitmapByteCount", "numericCount", "bypassCount",
      "bitWidth", "step", "base", "scale", "selectedMode",
      "candidateStatus", "selectionStatus", "serializeAvailable",
      "candidateOwnerLive", "rawOwnerLive", "candidateTag", "rawTag"
    ))
    assert(Vector(
      result.selectedBlockByteCount.getWidth,
      result.candidateBlockByteCount.getWidth,
      result.rawBlockByteCount.getWidth,
      result.bypassByteCount.getWidth,
      result.codeByteCount.getWidth,
      result.codeBitCount.getWidth,
      result.bitmapByteCount.getWidth,
      result.numericCount.getWidth,
      result.bypassCount.getWidth,
      result.bitWidth.getWidth,
      result.step.getWidth,
      result.base.getWidth,
      result.scale.getWidth,
      result.selectedMode.getWidth,
      result.candidateStatus.getWidth,
      result.selectionStatus.getWidth,
      result.serializeAvailable.getWidth,
      result.candidateOwnerLive.getWidth,
      result.rawOwnerLive.getWidth
    ) == Vector(64, 64, 64, 64, 64, 64, 64, 7, 7, 7, 64, 64,
      9, 8, 4, 4, 1, 1, 1))
    Seq(result.rawTag, result.candidateTag).foreach { tag =>
      assert(tag.elements.keys.toVector ==
        Vector("lastBlock", "itemCount", "blockIndex", "frameId"))
    }

    val contract =
      Binary32OddLatticeBlockStrictSelectorContracts.selector(MaxBlockSize)
    assert(input(contract, "raw_descriptor").payload ==
      RawBlockArtifactStoreContracts.descriptor(
        ScalarFormat.binary32,
        MaxBlockSize
      ))
    assert(input(contract, "cost").payload ==
      Binary32OddLatticeBlockCostContracts.result(MaxBlockSize))
    assert(output(contract, "decision").payload ==
      Binary32OddLatticeBlockStrictSelectorContracts.result(MaxBlockSize))
  }

  it should "publish one deterministic schema-1.7 protocol contract" in {
    val first =
      Binary32OddLatticeBlockStrictSelectorContracts.selector(MaxBlockSize)
    val second =
      Binary32OddLatticeBlockStrictSelectorContracts.selector(MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.contractRevision == SchemaRevision(1, 1))
    assert(first.identity ==
      Binary32OddLatticeBlockStrictSelectorContracts.identity)
    assert(first.category == ModuleCategory.ProtocolController)
    assert(first.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(first.ports.map(_.name) ==
      Vector("raw_descriptor", "cost", "decision", "error", "busy"))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.contains(1))
    assert(first.inverse.isEmpty)
    assert(first.reuseScope ==
      ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"))
    assert(first.elaborationParameters ==
      ElaborationParameterBinding.canonical(
        "format" -> ScalarFormat.binary32.canonicalName,
        "max-block-size" -> "64",
        "selection-policy" -> "strict-smaller-raw-wins-tie"
      ))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "lock strict choice fallback terminal and ownership semantics" in {
    val contract =
      Binary32OddLatticeBlockStrictSelectorContracts.selector(MaxBlockSize)
    val rawText = input(contract, "raw_descriptor").description.toLowerCase
    val costText = input(contract, "cost").description.toLowerCase
    val outText = output(contract, "decision").description.toLowerCase
    val errorText = output(contract, "error").description.toLowerCase
    val bindings =
      Binary32OddLatticeBlockStrictSelectorContracts.result(MaxBlockSize)
        .parameters.map(binding => binding.name -> binding.value).toMap

    Vector("independently reserved", "full blocktag", "only a supported live")
      .foreach(text => assert(rawText.contains(text), text))
    Vector("enriched", "full tag", "candidateownerlive", "independent")
      .foreach(text => assert(costText.contains(text), text))
    Vector("all four tag fields", "strictly smaller", "ties", "all-bypass",
      "candidate-local", "terminal", "separate owner-live flags",
      "serializer commit", "terminal serializeavailable=false",
      "without waiting for a serializer commit", "multi-cycle",
      "ready/valid").foreach(text =>
      assert(outText.contains(text), text))
    Vector("decision-aligned", "one-shot", "terminal join", "serializable raw decision",
      "clean raw fallbacks produce no error").foreach(text =>
      assert(errorText.contains(text), text))

    assert(bindings("join-identity") == "exact-all-four-block-tag-fields")
    assert(bindings("candidate-selection-rule") ==
      "canonical-candidate-byte-count-strictly-less-than-raw")
    assert(bindings("terminal-rule") ==
      "raw-owner-unusable-or-full-tag-mismatch")
    assert(bindings("serializable-owner-release-rule") ==
      "parent-releases-each-live-owner-by-independent-returned-full-tag-after-serializer-commit")
    assert(bindings("terminal-owner-release-rule") ==
      "parent-releases-each-live-owner-by-independent-returned-full-tag-after-terminal-decision-handling")
  }

  it should "build a truthful dual-owner decision spine with three edges" in {
    val service =
      Binary32OddLatticeBlockStrictSelectorInstanceGraphs.service64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.nativeNodeCount == 1)
    assert(service.isFullyNative)

    val graph =
      Binary32OddLatticeBlockStrictSelectorInstanceGraphs.dualOwner64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(graph.identity ==
      Binary32OddLatticeBlockStrictSelectorInstanceGraphs.dualOwner64Identity)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 3)
    assert(graph.nativeNodeCount == 4)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("rawstore64", "candidatestore64", "blockcost64", "selector64"))
    assert(graph.edges.map(edge => edge.outputName -> edge.inputName).toSet ==
      Set(
        "descriptor" -> "descriptor",
        "cost" -> "cost",
        "descriptor" -> "raw_descriptor"
      ))
  }

  it should "reject every capacity outside the physical one-through-64 domain" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockStrictSelectorContracts.selector(capacity)
      }
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockStrictSelectorContracts.result(capacity)
      }
    }
    Seq(1, 2, 63, 64).foreach { capacity =>
      assert(Binary32OddLatticeBlockStrictSelectorContracts.selector(capacity)
        .elaborationParameters.exists(binding =>
          binding.name == "max-block-size" &&
            binding.value == capacity.toString))
    }
  }
}
