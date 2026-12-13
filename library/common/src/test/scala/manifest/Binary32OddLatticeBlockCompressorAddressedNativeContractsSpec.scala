/*
 * ReMoZ | manifest | Binary32OddLatticeBlockCompressorAddressedNativeContractsSpec
 *
 * - Reuse exact scalar, BOL1-byte, and durable completion schemas.
 * - Publish one deterministic bounded schema-1.7 format contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the connected forward block boundary without claiming a frame codec. */
class Binary32OddLatticeBlockCompressorAddressedNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native connected addressed BOL1 block compressor contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "reuse exact scalar, BOL1-byte, and durable completion schemas" in {
    val contract =
      Binary32OddLatticeBlockCompressorAddressedContracts.compressor(MaxBlockSize)

    assert(input(contract, "in").payload ==
      RawBlockArtifactStoreContracts.scalarInput(
        ScalarFormat.binary32, MaxBlockSize))
    assert(output(contract, "out").payload ==
      Binary32OddLatticeFrameHeaderContracts.bytes)
    assert(output(contract, "completion").payload ==
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.completion)
    assert(Binary32OddLatticeBlockCompressorAddressedContracts
      .input(MaxBlockSize).lanes == 1)
    assert(Binary32OddLatticeBlockCompressorAddressedContracts
      .input(MaxBlockSize).format == ScalarFormat.binary32)
  }

  it should "publish one deterministic bounded schema-1.7 format contract" in {
    val first =
      Binary32OddLatticeBlockCompressorAddressedContracts.compressor(MaxBlockSize)
    val second =
      Binary32OddLatticeBlockCompressorAddressedContracts.compressor(MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 0))
    assert(first.identity ==
      Binary32OddLatticeBlockCompressorAddressedContracts.identity)
    assert(first.category == ModuleCategory.FormatEncapsulation)
    assert(first.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(first.ports.map(_.name) ==
      Vector("command", "in", "out", "completion", "error", "busy"))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.AbsoluteErrorBound(
      "command.error_bound_bits for every successfully serialized numeric position; raw and bypass positions preserve exact stored bits"))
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

  it should "freeze scalar cardinality and command-counted truncation responsibility" in {
    val contract =
      Binary32OddLatticeBlockCompressorAddressedContracts.compressor(MaxBlockSize)
    val commandText = input(contract, "command").description.toLowerCase
    val inputText = input(contract, "in").description.toLowerCase

    Vector("authoritative full blocktag", "positive finite nonzero",
      "defines the exact transaction extent").foreach(text =>
      assert(commandText.contains(text), text))
    Vector("exactly command.tag.itemcount", "nsamples must equal one",
      "command-counted rather than marker-terminated", "complete commanded extent",
      "truncated producer", "no abort input", "all itemcount transfers").foreach(
      text => assert(inputText.contains(text), text))
  }

  it should "state strict fallback, bounded proof, exact bytes, and release completion" in {
    val contract =
      Binary32OddLatticeBlockCompressorAddressedContracts.compressor(MaxBlockSize)
    val outText = output(contract, "out").description.toLowerCase
    val completionText = output(contract, "completion").description.toLowerCase
    val errorText = output(contract, "error").description.toLowerCase

    Vector("canonical bol1", "raw wins every exact-cost tie",
      "frameend is true only", "no common 20-byte frame header").foreach(text =>
      assert(outText.contains(text), text))
    Vector("every advertised raw or candidate owner", "exact-full-tag release",
      "exact committed block-byte count", "no committed bytes").foreach(text =>
      assert(completionText.contains(text), text))
    Vector("at most one first-observed", "clean raw fallback",
      "durable commit result").foreach(text =>
      assert(errorText.contains(text), text))
  }

  it should "freeze all nine internal services and parent-local coordination" in {
    val contract =
      Binary32OddLatticeBlockCompressorAddressedContracts.compressor(MaxBlockSize)
    val parameters = contract.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap

    assert(parameters("format") == ScalarFormat.binary32.canonicalName)
    assert(parameters("input-lanes") == "1")
    assert(parameters("input-nsamples") == "exactly-one")
    assert(parameters("max-block-size") == "64")
    assert(parameters("output-bytes-per-beat") == "1")
    assert(parameters("transaction-termination") ==
      "authoritative-command-item-count")
    assert(parameters("truncation-policy") ==
      "parent-must-deliver-full-count-no-local-abort")
    assert(parameters("source-fork") ==
      "atomic-raw-store-and-floating-domain-dual-accept")
    assert(parameters("raw-read-arbitration") ==
      "proof-priority-one-outstanding-with-retained-response-owner")
    assert(parameters("service-scope") ==
      "one-bol1-block-not-complete-frame-codec")

    val internalKeys = parameters.keySet.filter(_.startsWith("internal-"))
    assert(internalKeys == Set(
      "internal-candidate-store", "internal-cost", "internal-dyadic",
      "internal-proof", "internal-raw-store", "internal-scaler",
      "internal-scheduled-serializer", "internal-selector",
      "internal-splitter"))
  }

  it should "register the wrapper service and its truthful nine-node direct-edge graph" in {
    val service =
      Binary32OddLatticeBlockCompressorAddressedInstanceGraphs.service64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(service.identity ==
      Binary32OddLatticeBlockCompressorAddressedInstanceGraphs.service64Identity)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.isFullyNative)

    val implementation =
      Binary32OddLatticeBlockCompressorAddressedInstanceGraphs.implementation64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(implementation.identity ==
      Binary32OddLatticeBlockCompressorAddressedInstanceGraphs
        .implementation64Identity)
    assert(implementation.nodeCount == 9)
    assert(implementation.edgeCount == 13)
    assert(implementation.nativeNodeCount == 9)
    assert(implementation.legacyNodeCount == 0)
    assert(implementation.isFullyNative)
    assert(implementation.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").sorted == Vector(
      "candidatestore64.descriptor->cost64.descriptor",
      "candidatestore64.read_out->scheduled64.candidate_read_out",
      "cost64.cost->selector64.cost",
      "dyadic1.out->scaler64.in",
      "proof64.candidate->candidatestore64.candidate_in",
      "proof64.decision->candidatestore64.decision",
      "rawstore64.descriptor->selector64.raw_descriptor",
      "scaler64.out->proof64.scaled_in",
      "scheduled64.candidate_read->candidatestore64.read",
      "scheduled64.candidate_release->candidatestore64.release",
      "scheduled64.raw_release->rawstore64.release",
      "selector64.decision->scheduled64.decision",
      "splitter1.out->dyadic1.in"
    ))
  }

  it should "enforce the connected physical block-capacity domain" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockCompressorAddressedContracts.compressor(capacity)
      }
    }
    Seq(1, 2, 63, 64).foreach { capacity =>
      val contract =
        Binary32OddLatticeBlockCompressorAddressedContracts.compressor(capacity)
      assert(contract.elaborationParameters.exists(binding =>
        binding.name == "max-block-size" &&
          binding.value == capacity.toString))
    }
  }
}
