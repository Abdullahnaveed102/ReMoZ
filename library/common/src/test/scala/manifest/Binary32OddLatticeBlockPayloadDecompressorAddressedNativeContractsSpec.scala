/*
 * ReMoZ | manifest |
 *   Binary32OddLatticeBlockPayloadDecompressorAddressedNativeContractsSpec
 *
 * - Reuse the parser command/byte and reconstructor result schemas exactly.
 * - Publish one deterministic exact schema-1.7 format contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the connected strict block inverse without overstating a frame codec. */
class Binary32OddLatticeBlockPayloadDecompressorAddressedNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native connected addressed BOL1 block payload decompressor contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "reuse the parser command/byte and reconstructor result schemas exactly" in {
    val contract =
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
        .decompressor(MaxBlockSize)

    assert(input(contract, "command").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.command(
        MaxBlockSize))
    assert(input(contract, "in").payload ==
      Binary32OddLatticeFrameHeaderContracts.bytes)
    assert(output(contract, "decision").payload ==
      Binary32OddLatticeBlockReconstructorAddressedContracts.decision(
        MaxBlockSize))
    assert(output(contract, "reconstructed").payload ==
      Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructed)
    assert(Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
      .reconstructed.format == ScalarFormat.binary32)
  }

  it should "publish one deterministic exact schema-1.7 format contract" in {
    val first =
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
        .decompressor(MaxBlockSize)
    val second =
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
        .decompressor(MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 1))
    assert(first.identity ==
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.identity)
    assert(first.category == ModuleCategory.FormatEncapsulation)
    assert(first.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(first.ports.map(_.name) ==
      Vector("command", "in", "decision", "reconstructed", "error", "busy"))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.contains(MaxBlockSize))
    assert(first.inverse.isEmpty)
    assert(first.reuseScope ==
      ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "freeze strict no-leak reconstruction and parent frame responsibilities" in {
    val contract =
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
        .decompressor(MaxBlockSize)
    val commandText = input(contract, "command").description.toLowerCase
    val inputText = input(contract, "in").description.toLowerCase
    val decisionText = output(contract, "decision").description.toLowerCase
    val reconstructedText = output(contract, "reconstructed").description.toLowerCase
    val errorText = output(contract, "error").description.toLowerCase

    Vector("authoritative full blocktag", "validated frame header",
      "before offering any byte").foreach(text =>
      assert(commandText.contains(text), text))
    Vector("exact uninterrupted bytes", "canonical padding", "no block-local",
      "abort and discard the complete surrounding frame").foreach(text =>
      assert(inputText.contains(text), text))
    Vector("complete payload", "private artifact", "aggregate count/width audit",
      "unavailable decision exposes no sample", "registered validation phases",
      "before state or ownership changes").foreach(text =>
      assert(decisionText.contains(text), text))
    Vector("only after an accepted successful decision", "raw and bypass words copy",
      "never expose a partial block").foreach(text =>
      assert(reconstructedText.contains(text), text))
    Vector("strict parsing or checked reconstruction", "durable block result",
      "abort the whole bol1 frame").foreach(text =>
      assert(errorText.contains(text), text))
  }

  it should "state that the public boundary is one block and not a complete frame codec" in {
    val contract =
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
        .decompressor(MaxBlockSize)
    val parameters = contract.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap

    assert(parameters("format") == ScalarFormat.binary32.canonicalName)
    assert(parameters("input-bytes-per-beat") == "1")
    assert(parameters("internal-parser") ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.identity.value)
    assert(parameters("internal-reconstructor") ==
      Binary32OddLatticeBlockReconstructorAddressedContracts.identity.value)
    assert(parameters("max-block-size") == "64")
    assert(parameters("parent-responsibility") ==
      "validated-header-tag-routing-and-whole-frame-abort")
    assert(parameters("registered-child-phases") ==
      "parser-response-audits-and-reconstructor-descriptor-validation")
    assert(parameters("service-scope") ==
      "one-bol1-block-not-complete-frame-codec")
  }

  it should "connect parser ownership to reconstruction with four native edges" in {
    val graph =
      Binary32OddLatticeBlockPayloadDecompressorAddressedInstanceGraphs.connected64
        .fold(issues => fail(issues.mkString(", ")), identity)

    assert(graph.identity ==
      Binary32OddLatticeBlockPayloadDecompressorAddressedInstanceGraphs
        .connected64Identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 4)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").sorted == Vector(
      "parser64.descriptor->reconstructor64.descriptor",
      "parser64.read_out->reconstructor64.read_out",
      "reconstructor64.read->parser64.read",
      "reconstructor64.release->parser64.release"
    ))
  }

  it should "enforce the connected physical capacity domain" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
          .decompressor(capacity)
      }
    }
    Seq(1, 2, 63, 64).foreach { capacity =>
      val contract =
        Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
          .decompressor(capacity)
      assert(contract.maxOutputPerInput.contains(capacity))
    }
  }
}
