/*
 * ReMoZ | manifest | Binary32OddLatticeCandidateArtifactStoreNativeContractsSpec
 *
 * - Match every physical descriptor, addressed, and ownership field.
 * - Publish a deterministic schema-1.7 addressed storage contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native boundary and truthful graph of the durable BOL1 candidate. */
class Binary32OddLatticeCandidateArtifactStoreNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native binary32 odd-lattice candidate artifact store contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "match every physical descriptor, addressed, and ownership field" in {
    val descriptor =
      new Binary32OddLatticeCandidateArtifactDescriptor(MaxBlockSize)
    val read = new Binary32OddLatticeCandidateReadRequest(MaxBlockSize)
    val response = new Binary32OddLatticeCandidateReadResponse(MaxBlockSize)
    val release = new Binary32OddLatticeCandidateRelease

    assert(descriptor.elements.keys.toVector == Vector(
      "bypassCount", "bitWidth", "step", "base", "scale",
      "selectionStatus", "candidateAvailable", "tag"
    ))
    assert(Vector(
      descriptor.bypassCount.getWidth,
      descriptor.bitWidth.getWidth,
      descriptor.step.getWidth,
      descriptor.base.getWidth,
      descriptor.scale.getWidth,
      descriptor.selectionStatus.getWidth,
      descriptor.candidateAvailable.getWidth
    ) == Vector(7, 7, 64, 64, 9, 4, 1))
    assert(descriptor.tag.elements.keys.toVector ==
      Vector("lastBlock", "itemCount", "blockIndex", "frameId"))

    assert(read.elements.keys.toVector == Vector("position", "tag"))
    assert(read.position.getWidth == 6)
    assert(response.elements.keys.toVector == Vector(
      "bypass", "bypassBits", "code", "position", "tag"
    ))
    assert(Vector(response.bypass.getWidth, response.bypassBits.getWidth,
      response.code.getWidth, response.position.getWidth) ==
      Vector(1, 32, 64, 6))
    assert(release.elements.keys.toVector == Vector("tag"))

    val contract =
      Binary32OddLatticeCandidateArtifactStoreContracts.store(MaxBlockSize)
    assert(input(contract, "decision").payload ==
      Binary32OddLatticeProofBlockContracts.decision(MaxBlockSize))
    assert(input(contract, "candidate_in").payload ==
      Binary32OddLatticeProofBlockContracts.candidate(MaxBlockSize))
    assert(output(contract, "descriptor").payload ==
      Binary32OddLatticeCandidateArtifactStoreContracts.descriptor(MaxBlockSize))
    assert(input(contract, "read").payload ==
      Binary32OddLatticeCandidateArtifactStoreContracts.readRequest(MaxBlockSize))
    assert(output(contract, "read_out").payload ==
      Binary32OddLatticeCandidateArtifactStoreContracts.readResponse(MaxBlockSize))
    assert(input(contract, "release").payload ==
      Binary32OddLatticeCandidateArtifactStoreContracts.release(MaxBlockSize))
  }

  it should "publish a deterministic schema-1.7 addressed storage contract" in {
    val first =
      Binary32OddLatticeCandidateArtifactStoreContracts.store(MaxBlockSize)
    val second =
      Binary32OddLatticeCandidateArtifactStoreContracts.store(MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 1))
    assert(first.identity ==
      Binary32OddLatticeCandidateArtifactStoreContracts.identity)
    assert(first.category == ModuleCategory.StorageBuffering)
    assert(first.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(first.ports.map(_.name) == Vector(
      "decision", "candidate_in", "descriptor", "read", "read_out",
      "release", "error", "busy"
    ))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.isEmpty)
    assert(first.inverse.isEmpty)
    assert(first.reuseScope == ReuseScope.PipelineRecipe("binary32proof"))
    assert(first.elaborationParameters == ElaborationParameterBinding.canonical(
      "candidate-code-format" -> ScalarFormat.UInt(64).canonicalName,
      "format" -> ScalarFormat.binary32.canonicalName,
      "max-block-size" -> "64",
      "storage" -> "sync-read-memory"
    ))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "state atomic publication, canonical all-bypass metadata, and exact release" in {
    val contract =
      Binary32OddLatticeCandidateArtifactStoreContracts.store(MaxBlockSize)
    val decisionText = input(contract, "decision").description.toLowerCase
    val candidateText = input(contract, "candidate_in").description.toLowerCase
    val descriptorText = output(contract, "descriptor").description.toLowerCase
    val readText = input(contract, "read").description.toLowerCase
    val responseText = output(contract, "read_out").description.toLowerCase
    val releaseText = input(contract, "release").description.toLowerCase
    val busyText = output(contract, "busy").description.toLowerCase

    Vector("candidateavailable must equal success", "positive and odd",
      "consumes no candidate beat", "terminal non-owning outcome",
      "compliant producer must not issue candidate data").foreach(text =>
      assert(decisionText.contains(text), text))
    Vector("one registered finalization cycle",
      "no descriptor or readable entry is exposed early",
      "scale=0, base=0, step=1", "bitwidth=0").foreach(text =>
      assert(candidateText.contains(text), text))
    Vector("only after every candidate beat validates", "bypass count",
      "own no readable store").foreach(text =>
      assert(descriptorText.contains(text), text))
    Vector("exact full block tag", "asserted request fences release",
      "preserving the artifact").foreach(text =>
      assert(readText.contains(text), text))
    Vector("stable under backpressure", "format-neutral").foreach(text =>
      assert(responseText.contains(text), text))
    Vector("no memory read or response is pending", "exact full-tag match",
      "preserves the live artifact").foreach(text =>
      assert(releaseText.contains(text), text))
    assert(busyText.contains("capturing, finalizing, publishing"))
    assert(busyText.contains("low only when another proof decision may start"))
  }

  it should "build one native service node and the exact two-edge proof connection" in {
    val service =
      Binary32OddLatticeCandidateArtifactStoreInstanceGraphs.service64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(service.identity ==
      Binary32OddLatticeCandidateArtifactStoreInstanceGraphs.service64Identity)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.nativeNodeCount == 1)
    assert(service.isFullyNative)

    val connected =
      Binary32OddLatticeCandidateArtifactStoreInstanceGraphs.proofToStore64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(connected.identity ==
      Binary32OddLatticeCandidateArtifactStoreInstanceGraphs.proofToStore64Identity)
    assert(connected.nodeCount == 2)
    assert(connected.edgeCount == 2)
    assert(connected.nativeNodeCount == 2)
    assert(connected.isFullyNative)
    assert(connected.registry.identities.map(_.instanceKey) ==
      Vector("proof64", "store64"))
    assert(connected.edges.map(edge =>
      edge.outputName -> edge.inputName).toSet == Set(
      "decision" -> "decision",
      "candidate" -> "candidate_in"
    ))
  }

  it should "reject unsupported capacities before contract or payload construction" in {
    assertThrows[IllegalArgumentException] {
      Binary32OddLatticeCandidateArtifactStoreContracts.store(0)
    }
    assertThrows[IllegalArgumentException] {
      Binary32OddLatticeCandidateArtifactStoreContracts.store(4097)
    }
    assertThrows[IllegalArgumentException] {
      Binary32OddLatticeCandidateArtifactStoreContracts.readRequest(0)
    }
  }
}
