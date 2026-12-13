/*
 * ReMoZ | manifest | Binary32OddLatticeBlockPayloadSerializerAddressedNativeContractsSpec
 *
 * - Publish one deterministic schema-1.7 format contract.
 * - Bind every physical command owner byte and outcome payload exactly.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the addressed BOL1 byte grammar and quiescent serializer boundary. */
class Binary32OddLatticeBlockPayloadSerializerAddressedNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native addressed BOL1 block payload serializer contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "publish one deterministic schema-1.7 format contract" in {
    val first =
      Binary32OddLatticeBlockPayloadSerializerAddressedContracts.serializer(
        MaxBlockSize)
    val second =
      Binary32OddLatticeBlockPayloadSerializerAddressedContracts.serializer(
        MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.contractRevision == SchemaRevision(1, 0))
    assert(first.identity ==
      Binary32OddLatticeBlockPayloadSerializerAddressedContracts.identity)
    assert(first.category == ModuleCategory.FormatEncapsulation)
    assert(first.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(first.ports.map(_.name) == Vector(
      "command", "raw_read", "raw_read_out", "candidate_read",
      "candidate_read_out", "out", "outcome", "error", "busy"))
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

  it should "bind every physical command owner byte and outcome payload exactly" in {
    val contract =
      Binary32OddLatticeBlockPayloadSerializerAddressedContracts.serializer(
        MaxBlockSize)

    assert(input(contract, "command").payload ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts
        .serializeCommand(MaxBlockSize))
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
    assert(output(contract, "outcome").payload ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.serializeOutcome)

    assert(output(contract, "raw_read").semantics.boundary ==
      BoundarySemantics.Addressed)
    assert(input(contract, "raw_read_out").semantics.ordering ==
      OrderingSemantics.InOrder)
    assert(output(contract, "candidate_read").semantics.ordering ==
      OrderingSemantics.ExplicitAddress)
    assert(output(contract, "out").semantics.boundary ==
      BoundarySemantics.Block)
  }

  it should "lock the internal reusable primitive recipe without false graph edges" in {
    val contract =
      Binary32OddLatticeBlockPayloadSerializerAddressedContracts.serializer(
        MaxBlockSize)
    val parameters =
      contract.elaborationParameters.map(binding => binding.name -> binding.value).toMap

    assert(parameters("internal-error-bound-decoder") ==
      PositiveBinary32ErrorBoundDecoderContracts.identity.value)
    assert(parameters("internal-radius-deriver") ==
      Binary32OddLatticeRadiusDeriverContracts.identity.value)
    assert(parameters("internal-code-packer") ==
      LsbReservoirContracts.writerIdentity.value)
    assert(parameters("internal-code-packer-max-field-bits") == "64")
    assert(parameters("internal-code-packer-word-bits") == "8")
    assert(parameters("storage-access") ==
      "fully-tagged-one-outstanding-addressed")

    val commandText = input(contract, "command").description.toLowerCase
    val candidateText =
      input(contract, "candidate_read_out").description.toLowerCase
    val outText = output(contract, "out").description.toLowerCase
    val outcomeText = output(contract, "outcome").description.toLowerCase
    val busyText = output(contract, "busy").description.toLowerCase

    Vector("strict-selection", "error-bound", "matching full",
      "raw/numeric/mixed", "exact raw", "live candidate")
      .foreach(text => assert(commandText.contains(text), text))
    Vector("exact full tag", "canonical", "audit", "drained")
      .foreach(text => assert(candidateText.contains(text), text))
    Vector("mode/count", "u32 little-endian", "lsb-position-first",
      "lsb-first", "canonical-zero high padding", "frameend",
      "backpressured").foreach(text => assert(outText.contains(text), text))
    Vector("quiescent", "committed=true", "exact command tag",
      "selectedblockbytecount", "committed=false", "partial block bytes",
      "abort").foreach(text => assert(outcomeText.contains(text), text))
    Vector("decoding", "re-deriving", "auditing/replaying",
      "backpressured quiescent outcome")
      .foreach(text => assert(busyText.contains(text), text))
  }

  it should "build standalone and connected scheduler serializer graphs" in {
    val service =
      Binary32OddLatticeBlockPayloadSerializerAddressedInstanceGraphs.service64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.nativeNodeCount == 1)
    assert(service.isFullyNative)

    val graph =
      Binary32OddLatticeBlockPayloadSerializerAddressedInstanceGraphs.scheduled64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(graph.identity ==
      Binary32OddLatticeBlockPayloadSerializerAddressedInstanceGraphs
        .scheduled64Identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 2)
    assert(graph.nativeNodeCount == 2)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("scheduler64", "serializer64"))
    assert(graph.edges.map(edge =>
      (edge.outputName, edge.inputName)).toSet == Set(
      ("serializer_command", "command"),
      ("outcome", "serializer_outcome")
    ))
  }

  it should "reject capacities outside the physical one-through-64 domain" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockPayloadSerializerAddressedContracts.serializer(
          capacity)
      }
    }
    Seq(1, 2, 63, 64).foreach { capacity =>
      assert(Binary32OddLatticeBlockPayloadSerializerAddressedContracts
        .serializer(capacity).elaborationParameters.exists(binding =>
          binding.name == "max-block-size" &&
            binding.value == capacity.toString))
    }
  }
}
