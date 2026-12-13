/*
 * ReMoZ | manifest | Binary32OddLatticeBlockCostNativeContractsSpec
 *
 * - Match the exact physical result fields and widths.
 * - Freeze deterministic schema-1.7 protocol-control classification.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.Binary32OddLatticeBlockCostResult
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the exact grammar-specific BOL1 block-cost boundary and native graph. */
class Binary32OddLatticeBlockCostNativeContractsSpec extends AnyFlatSpec {
  behavior of "native binary32 odd-lattice BOL1 block-cost contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "match the exact physical result fields and widths" in {
    val result = new Binary32OddLatticeBlockCostResult(MaxBlockSize)
    assert(result.elements.keys.toVector == Vector(
      "candidateBlockByteCount", "rawBlockByteCount", "bypassByteCount",
      "codeByteCount", "codeBitCount", "bitmapByteCount", "numericCount",
      "candidateMode", "bypassCount", "bitWidth", "step", "base", "scale",
      "selectionStatus", "candidateCostAvailable", "candidateOwnerLive",
      "rawCostAvailable", "tag"
    ))
    assert(Vector(
      result.candidateBlockByteCount.getWidth,
      result.rawBlockByteCount.getWidth,
      result.bypassByteCount.getWidth,
      result.codeByteCount.getWidth,
      result.codeBitCount.getWidth,
      result.bitmapByteCount.getWidth,
      result.numericCount.getWidth,
      result.candidateMode.getWidth,
      result.bypassCount.getWidth,
      result.bitWidth.getWidth,
      result.step.getWidth,
      result.base.getWidth,
      result.scale.getWidth,
      result.selectionStatus.getWidth,
      result.candidateCostAvailable.getWidth,
      result.candidateOwnerLive.getWidth,
      result.rawCostAvailable.getWidth
    ) == Vector(64, 64, 64, 64, 64, 64, 7, 8, 7, 7, 64, 64,
      9, 4, 1, 1, 1))
    assert(result.tag.elements.keys.toVector ==
      Vector("lastBlock", "itemCount", "blockIndex", "frameId"))

    val contract =
      Binary32OddLatticeBlockCostContracts.calculator(MaxBlockSize)
    assert(input(contract, "descriptor").payload ==
      Binary32OddLatticeCandidateArtifactStoreContracts.descriptor(
        MaxBlockSize
      ))
    assert(output(contract, "cost").payload ==
      Binary32OddLatticeBlockCostContracts.result(MaxBlockSize))
  }

  it should "freeze deterministic schema-1.7 protocol-control classification" in {
    val first = Binary32OddLatticeBlockCostContracts.calculator(MaxBlockSize)
    val second = Binary32OddLatticeBlockCostContracts.calculator(MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 1))
    assert(first.identity == Binary32OddLatticeBlockCostContracts.identity)
    assert(first.category == ModuleCategory.ProtocolController)
    assert(first.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(first.ports.map(_.name) == Vector("descriptor", "cost", "error"))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.contains(1))
    assert(first.inverse.isEmpty)
    assert(first.reuseScope ==
      ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"))
    assert(first.elaborationParameters ==
      ElaborationParameterBinding.canonical(
        "candidate-fixed-prefix-bytes" -> "13",
        "format" -> ScalarFormat.binary32.canonicalName,
        "frame-header-bytes-excluded" -> "20",
        "max-block-size" -> "64",
        "raw-prefix-bytes" -> "2"
      ))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "freeze exact modes formulas step omission and failure semantics" in {
    val contract =
      Binary32OddLatticeBlockCostContracts.calculator(MaxBlockSize)
    val inText = input(contract, "descriptor").description.toLowerCase
    val outText = output(contract, "cost").description.toLowerCase
    val errorText = output(contract, "error").description.toLowerCase
    val result = Binary32OddLatticeBlockCostContracts.result(MaxBlockSize)
    val bindings = result.parameters.map(binding =>
      binding.name -> binding.value).toMap

    Vector("candidateavailable must equal success", "positive odd step",
      "bitwidth in [0,64]", "bypasscount no greater", "all-bypass",
      "scale=0, base=0, step=1, bitwidth=0").foreach(text =>
      assert(inText.contains(text), text))
    Vector("2+4*n", "mode 0x01", "mode 0x02", "13+",
      "ceil(n/8)", "ceil((n-b)*w/8)", "4*b", "all-bypass",
      "candidate cost unavailable", "advertised readable ownership",
      "independently of cost validity", "exact scale, base, step, bitwidth",
      "full blocktag",
      "excludes the common 20-byte frame prefix", "stable under backpressure")
      .foreach(text => assert(outText.contains(text), text))
    Vector("protocolviolation", "accompanying result", "suppresses candidate",
      "raw availability", "if and only if itemcount remains supported",
      "advertised candidate owner remains explicitly live",
      "no sample or artifact read", "recover").foreach(text =>
      assert(errorText.contains(text), text))

    assert(bindings("raw-mode") == "0x00")
    assert(bindings("candidate-dense-mode") == "0x01")
    assert(bindings("candidate-mixed-mode") == "0x02")
    assert(bindings("raw-cost-formula") ==
      "two-byte-prefix-plus-four-bytes-per-item")
    assert(bindings("candidate-fixed-prefix-bytes") == "13")
    assert(bindings("frame-header-accounting") ==
      "excluded-common-20-byte-prefix")
    assert(bindings("step-wire-policy") ==
      "carried-exactly-from-owner-descriptor")
    assert(bindings("serialized-step-policy") ==
      "omitted-rederive-exactly-from-frame-error-bound-and-block-scale")
    assert(bindings("all-bypass-policy") == "raw-only")
    assert(bindings("candidate-owner-live-semantics") ==
      "advertised-readable-owner-independent-of-cost-validity")
    assert(bindings("candidate-owner-metadata-semantics") ==
      "exact-source-descriptor-when-owner-live-canonical-zero-otherwise")
    assert(bindings("full-tag-policy") ==
      "carried-exactly-from-owner-descriptor")
  }

  it should "build a native service and one exact descriptor connection" in {
    val service = Binary32OddLatticeBlockCostInstanceGraphs.service64
      .fold(issues => fail(issues.mkString(", ")), identity)
    assert(service.identity ==
      Binary32OddLatticeBlockCostInstanceGraphs.service64Identity)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.nativeNodeCount == 1)
    assert(service.isFullyNative)

    val connected = Binary32OddLatticeBlockCostInstanceGraphs.storeToCost64
      .fold(issues => fail(issues.mkString(", ")), identity)
    assert(connected.identity ==
      Binary32OddLatticeBlockCostInstanceGraphs.storeToCost64Identity)
    assert(connected.nodeCount == 2)
    assert(connected.edgeCount == 1)
    assert(connected.nativeNodeCount == 2)
    assert(connected.isFullyNative)
    assert(connected.registry.identities.map(_.instanceKey) ==
      Vector("blockcost64", "store64"))
    assert(connected.edges.map(edge =>
      edge.outputName -> edge.inputName) ==
      Vector("descriptor" -> "descriptor"))
  }

  it should "reject every capacity outside the physical one-through-64 domain" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockCostContracts.calculator(capacity)
      }
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockCostContracts.result(capacity)
      }
    }
    Seq(1, 2, 63, 64).foreach { capacity =>
      assert(Binary32OddLatticeBlockCostContracts.calculator(capacity)
        .elaborationParameters.exists(binding =>
          binding.name == "max-block-size" &&
            binding.value == capacity.toString))
    }
  }
}
