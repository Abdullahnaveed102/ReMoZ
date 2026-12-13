/*
 * ReMoZ | manifest | Binary32OddLatticeBlockCommitReleaseSchedulerNativeContractsSpec
 *
 * - Match the physical command outcome and completion records.
 * - Publish one deterministic schema-1.7 protocol contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  Binary32OddLatticeBlockCommitResult,
  Binary32OddLatticeBlockSerializeCommand,
  Binary32OddLatticeBlockSerializeOutcome
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native BOL1 commit, failure-drain, and dual-release boundary. */
class Binary32OddLatticeBlockCommitReleaseSchedulerNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native BOL1 block commit/release scheduler contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "match the physical command outcome and completion records" in {
    val command = new Binary32OddLatticeBlockSerializeCommand(MaxBlockSize)
    assert(command.elements.keys.toVector == Vector(
      "errorBoundBits", "selection"))
    assert(command.errorBoundBits.getWidth == 32)

    val outcome = new Binary32OddLatticeBlockSerializeOutcome
    assert(outcome.elements.keys.toVector == Vector(
      "committedByteCount", "committed", "status", "tag"))
    assert(outcome.committedByteCount.getWidth == 64)
    assert(outcome.committed.getWidth == 1)
    assert(outcome.status.getWidth == 4)

    val completion = new Binary32OddLatticeBlockCommitResult
    assert(completion.elements.keys.toVector == Vector(
      "candidateOwnerReleased", "rawOwnerReleased", "committedByteCount",
      "serialized", "status", "candidateTag", "rawTag"))
    assert(Vector(
      completion.candidateOwnerReleased.getWidth,
      completion.rawOwnerReleased.getWidth,
      completion.committedByteCount.getWidth,
      completion.serialized.getWidth,
      completion.status.getWidth
    ) == Vector(1, 1, 64, 1, 4))
  }

  it should "publish one deterministic schema-1.7 protocol contract" in {
    val first =
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.scheduler(
        MaxBlockSize)
    val second =
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.scheduler(
        MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.contractRevision == SchemaRevision(1, 0))
    assert(first.identity ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.identity)
    assert(first.category == ModuleCategory.ProtocolController)
    assert(first.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(first.ports.map(_.name) == Vector(
      "decision", "error_bound_bits", "serializer_command",
      "serializer_outcome", "raw_release", "candidate_release",
      "completion", "error", "busy"))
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
        "owner-count" -> "2",
        "release-policy" ->
          "parallel-independent-after-quiescent-outcome"
      ))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "bind the selector owners and serializer records exactly" in {
    val contract =
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.scheduler(
        MaxBlockSize)

    assert(input(contract, "decision").payload ==
      Binary32OddLatticeBlockStrictSelectorContracts.result(MaxBlockSize))
    assert(input(contract, "error_bound_bits").payload == PayloadType.Scalar(
      ScalarFormat.binary32,
      lanes = 1,
      envelope = ScalarEnvelope.BareCombinational
    ))
    assert(output(contract, "serializer_command").payload ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts
        .serializeCommand(MaxBlockSize))
    assert(input(contract, "serializer_outcome").payload ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.serializeOutcome)
    assert(output(contract, "raw_release").payload ==
      RawBlockArtifactStoreContracts.release(
        ScalarFormat.binary32,
        MaxBlockSize
      ))
    assert(output(contract, "candidate_release").payload ==
      Binary32OddLatticeCandidateArtifactStoreContracts.release(MaxBlockSize))
    assert(output(contract, "completion").payload ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.completion)
  }

  it should "state commit failure-drain terminal and independent-release rules" in {
    val contract =
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.scheduler(
        MaxBlockSize)
    val decisionText = input(contract, "decision").description.toLowerCase
    val commandText = output(contract, "serializer_command").description.toLowerCase
    val outcomeText = input(contract, "serializer_outcome").description.toLowerCase
    val rawText = output(contract, "raw_release").description.toLowerCase
    val candidateText =
      output(contract, "candidate_release").description.toLowerCase
    val completionText = output(contract, "completion").description.toLowerCase

    Vector("matching full tags", "terminal", "independent tags",
      "owner-live").foreach(text => assert(decisionText.contains(text), text))
    Vector("stable command", "terminal", "no command")
      .foreach(text => assert(commandText.contains(text), text))
    Vector("quiescent", "exact full command tag", "selected byte count",
      "all accepted reads", "drained")
      .foreach(text => assert(outcomeText.contains(text), text))
    Vector("rawtag", "iff rawownerlive", "successful commit",
      "quiescent serializer failure", "terminal decision")
      .foreach(text => assert(rawText.contains(text), text))
    Vector("candidatetag", "iff candidateownerlive", "independent")
      .foreach(text => assert(candidateText.contains(text), text))
    Vector("every advertised live owner", "success", "exact serializer commit",
      "cleanup").foreach(text => assert(completionText.contains(text), text))
  }

  it should "reject capacities outside the physical one-through-64 domain" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockCommitReleaseSchedulerContracts.scheduler(
          capacity)
      }
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockCommitReleaseSchedulerContracts.serializeCommand(
          capacity)
      }
    }
    Seq(1, 2, 63, 64).foreach { capacity =>
      assert(Binary32OddLatticeBlockCommitReleaseSchedulerContracts
        .scheduler(capacity).elaborationParameters.exists(binding =>
          binding.name == "max-block-size" &&
            binding.value == capacity.toString))
    }
  }
}
