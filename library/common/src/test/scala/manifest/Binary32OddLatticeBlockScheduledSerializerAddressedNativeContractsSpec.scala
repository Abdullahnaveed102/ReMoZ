/*
 * ReMoZ | manifest |
 *   Binary32OddLatticeBlockScheduledSerializerAddressedNativeContractsSpec
 *
 * - Publish one deterministic schema-1.7 format-boundary contract.
 * - Bind every exposed wrapper payload to its exact child boundary.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the complete scheduled BOL1 serialization and cleanup boundary. */
class Binary32OddLatticeBlockScheduledSerializerAddressedNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native scheduled addressed BOL1 block serializer contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "publish one deterministic schema-1.7 format-boundary contract" in {
    val first =
      Binary32OddLatticeBlockScheduledSerializerAddressedContracts.serializer(
        MaxBlockSize)
    val second =
      Binary32OddLatticeBlockScheduledSerializerAddressedContracts.serializer(
        MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.contractRevision == SchemaRevision(1, 0))
    assert(first.identity ==
      Binary32OddLatticeBlockScheduledSerializerAddressedContracts.identity)
    assert(first.category == ModuleCategory.FormatEncapsulation)
    assert(first.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(first.ports.map(_.name) == Vector(
      "decision", "error_bound_bits", "raw_read", "raw_read_out",
      "candidate_read", "candidate_read_out", "out", "raw_release",
      "candidate_release", "completion", "error", "busy"))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.isEmpty)
    assert(first.inverse.isEmpty)
    assert(first.reuseScope ==
      ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "bind every exposed wrapper payload to its exact child boundary" in {
    val contract =
      Binary32OddLatticeBlockScheduledSerializerAddressedContracts.serializer(
        MaxBlockSize)

    assert(input(contract, "decision").payload ==
      Binary32OddLatticeBlockStrictSelectorContracts.result(MaxBlockSize))
    assert(input(contract, "error_bound_bits").payload == PayloadType.Scalar(
      ScalarFormat.binary32,
      lanes = 1,
      envelope = ScalarEnvelope.BareCombinational
    ))
    assert(output(contract, "raw_read").payload ==
      RawBlockArtifactStoreContracts.readRequest(
        ScalarFormat.binary32,
        MaxBlockSize
      ))
    assert(input(contract, "raw_read_out").payload ==
      RawBlockArtifactStoreContracts.readResponse(
        ScalarFormat.binary32,
        MaxBlockSize
      ))
    assert(output(contract, "candidate_read").payload ==
      Binary32OddLatticeCandidateArtifactStoreContracts.readRequest(
        MaxBlockSize))
    assert(input(contract, "candidate_read_out").payload ==
      Binary32OddLatticeCandidateArtifactStoreContracts.readResponse(
        MaxBlockSize))
    assert(output(contract, "out").payload ==
      Binary32OddLatticeFrameHeaderContracts.bytes)
    assert(output(contract, "raw_release").payload ==
      RawBlockArtifactStoreContracts.release(
        ScalarFormat.binary32,
        MaxBlockSize
      ))
    assert(output(contract, "candidate_release").payload ==
      Binary32OddLatticeCandidateArtifactStoreContracts.release(MaxBlockSize))
    assert(output(contract, "completion").payload ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.completion)

    assert(output(contract, "raw_read").semantics.ordering ==
      OrderingSemantics.ExplicitAddress)
    assert(input(contract, "candidate_read_out").semantics.boundary ==
      BoundarySemantics.Addressed)
    assert(output(contract, "out").semantics.boundary ==
      BoundarySemantics.Block)
    assert(output(contract, "raw_release").semantics.transfer ==
      TransferProtocol.ReadyValid)
    assert(output(contract, "error").semantics.transfer ==
      TransferProtocol.ValidPulse)
  }

  it should "state final-byte quiescent-cleanup and diagnostic-authority rules" in {
    val contract =
      Binary32OddLatticeBlockScheduledSerializerAddressedContracts.serializer(
        MaxBlockSize)
    val decisionText = input(contract, "decision").description.toLowerCase
    val boundText = input(contract, "error_bound_bits").description.toLowerCase
    val rawReleaseText = output(contract, "raw_release").description.toLowerCase
    val candidateReleaseText =
      output(contract, "candidate_release").description.toLowerCase
    val completionText = output(contract, "completion").description.toLowerCase
    val errorText = output(contract, "error").description.toLowerCase
    val busyText = output(contract, "busy").description.toLowerCase

    Vector("strict-selection", "matching", "terminal", "owner release")
      .foreach(text => assert(decisionText.contains(text), text))
    Vector("positive finite nonzero", "atomically", "backpressured")
      .foreach(text => assert(boundText.contains(text), text))
    Vector("rawtag", "iff rawownerlive", "final-byte commit",
      "quiescent", "independently")
      .foreach(text => assert(rawReleaseText.contains(text), text))
    Vector("candidatetag", "iff candidateownerlive", "final-byte commit",
      "quiescent failure", "independent")
      .foreach(text => assert(candidateReleaseText.contains(text), text))
    Vector("every advertised live owner", "authoritative", "exact selected byte",
      "explicit cleanup")
      .foreach(text => assert(completionText.contains(text), text))
    Vector("scheduler-authoritative", "not re-emitted", "durable")
      .foreach(text => assert(errorText.contains(text), text))
    Vector("either internal child", "addressed reads", "quiescent outcome",
      "backpressured completion")
      .foreach(text => assert(busyText.contains(text), text))

    val parameters = contract.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap
    assert(parameters("internal-scheduler") ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.identity.value)
    assert(parameters("internal-payload-serializer") ==
      Binary32OddLatticeBlockPayloadSerializerAddressedContracts.identity.value)
    assert(parameters("diagnostic-authority") ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.identity.value)
    assert(parameters("internal-composition") ==
      "commit-release-scheduler-plus-addressed-payload-serializer")
    assert(parameters("release-policy") ==
      "parallel-independent-after-final-byte-or-quiescent-failure")
  }

  it should "build the wrapper service and reuse its exact two-child implementation graph" in {
    val service =
      Binary32OddLatticeBlockScheduledSerializerAddressedInstanceGraphs.service64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(service.identity ==
      Binary32OddLatticeBlockScheduledSerializerAddressedInstanceGraphs
        .service64Identity)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.nativeNodeCount == 1)
    assert(service.isFullyNative)
    assert(service.registry.identities.map(_.instanceKey).toSet ==
      Set("scheduledserializer64"))

    val implementation =
      Binary32OddLatticeBlockScheduledSerializerAddressedInstanceGraphs
        .implementation64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(implementation.identity ==
      Binary32OddLatticeBlockPayloadSerializerAddressedInstanceGraphs
        .scheduled64Identity)
    assert(implementation.nodeCount == 2)
    assert(implementation.edgeCount == 2)
    assert(implementation.nativeNodeCount == 2)
    assert(implementation.isFullyNative)
    assert(implementation.registry.identities.map(_.instanceKey).toSet ==
      Set("scheduler64", "serializer64"))
    assert(implementation.edges.map(edge =>
      (edge.outputName, edge.inputName)).toSet == Set(
      ("serializer_command", "command"),
      ("outcome", "serializer_outcome")
    ))
  }

  it should "reject capacities outside the physical one-through-64 domain" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockScheduledSerializerAddressedContracts.serializer(
          capacity)
      }
    }
    Seq(1, 2, 63, 64).foreach { capacity =>
      assert(Binary32OddLatticeBlockScheduledSerializerAddressedContracts
        .serializer(capacity).elaborationParameters.exists(binding =>
          binding.name == "max-block-size" &&
            binding.value == capacity.toString))
    }
  }
}
