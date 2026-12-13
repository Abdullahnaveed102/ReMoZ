/*
 * ReMoZ | manifest | Binary32OddLatticeBlockReconstructorAddressedNativeContractsSpec
 *
 * - Match the physical parsed-artifact and reconstructed boundaries.
 * - Reuse the parser ownership schemas and candidate inverse outputs exactly.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.binary32proof.Binary32OddLatticeReconstructionDecision
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the checked ownership boundary between strict BOL1 parse and inverse. */
class Binary32OddLatticeBlockReconstructorAddressedNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native addressed BOL1 block reconstructor contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "match the physical parsed-artifact and reconstructed boundaries" in {
    val descriptor =
      new Binary32OddLatticeParsedBlockArtifactDescriptor(MaxBlockSize)
    val read = new Binary32OddLatticeParsedBlockReadRequest(MaxBlockSize)
    val response = new Binary32OddLatticeParsedBlockReadResponse(MaxBlockSize)
    val release = new Binary32OddLatticeParsedBlockRelease
    val decision = new Binary32OddLatticeReconstructionDecision(MaxBlockSize)
    val reconstructed = new SampleBeat(1, 32)

    assert(descriptor.elements.keys.toVector == Vector(
      "parsedBlockByteCount", "numericCount", "bypassCount", "bitWidth",
      "step", "base", "scale", "mode", "parseStatus",
      "artifactAvailable", "tag"))
    assert(Vector(
      descriptor.parsedBlockByteCount.getWidth,
      descriptor.numericCount.getWidth,
      descriptor.bypassCount.getWidth,
      descriptor.bitWidth.getWidth,
      descriptor.step.getWidth,
      descriptor.base.getWidth,
      descriptor.scale.getWidth,
      descriptor.mode.getWidth,
      descriptor.parseStatus.getWidth,
      descriptor.artifactAvailable.getWidth
    ) == Vector(64, 7, 7, 7, 64, 64, 9, 8, 4, 1))
    assert(read.elements.keys.toVector == Vector("position", "tag"))
    assert(read.position.getWidth == 6)
    assert(response.elements.keys.toVector == Vector(
      "bypass", "bypassBits", "code", "rawBits", "position", "tag"))
    assert(Vector(response.position.getWidth, response.rawBits.getWidth,
      response.code.getWidth, response.bypassBits.getWidth,
      response.bypass.getWidth) == Vector(6, 32, 64, 32, 1))
    assert(release.elements.keys.toVector == Vector("tag"))
    assert(decision.elements.keys.toVector ==
      Vector("reconstructionStatus", "reconstructedAvailable", "tag"))
    assert(reconstructed.elements.keys.toVector ==
      Vector("frameEnd", "frameStart", "nSamples", "samples"))
  }

  it should "reuse the parser ownership schemas and candidate inverse outputs exactly" in {
    val contract =
      Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructor(
        MaxBlockSize)

    assert(input(contract, "descriptor").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.descriptor(
        MaxBlockSize))
    assert(output(contract, "read").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.readRequest(
        MaxBlockSize))
    assert(input(contract, "read_out").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.readResponse(
        MaxBlockSize))
    assert(output(contract, "release").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.release(
        MaxBlockSize))
    assert(output(contract, "decision").payload ==
      Binary32OddLatticeCandidateReconstructorContracts.decision(
        MaxBlockSize))
    assert(output(contract, "reconstructed").payload ==
      Binary32OddLatticeCandidateReconstructorContracts.reconstructed)
  }

  it should "publish one deterministic exact schema-1.7 pipeline contract" in {
    val first =
      Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructor(
        MaxBlockSize)
    val second =
      Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructor(
        MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 2))
    assert(first.identity ==
      Binary32OddLatticeBlockReconstructorAddressedContracts.identity)
    assert(first.category == ModuleCategory.InterfaceAdapter)
    assert(first.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(first.ports.map(_.name) == Vector(
      "descriptor", "read", "read_out", "release", "decision",
      "reconstructed", "error", "busy"))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.contains(MaxBlockSize))
    assert(first.inverse.isEmpty)
    assert(first.reuseScope == ReuseScope.PipelineRecipe("binary32proof"))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "freeze addressed semantics aggregate validation and release ownership" in {
    val contract =
      Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructor(
        MaxBlockSize)
    val descriptorText = input(contract, "descriptor").description.toLowerCase
    val readText = output(contract, "read").description.toLowerCase
    val responseText = input(contract, "read_out").description.toLowerCase
    val releaseText = output(contract, "release").description.toLowerCase
    val decisionText = output(contract, "decision").description.toLowerCase
    val reconstructedText = output(contract, "reconstructed").description.toLowerCase
    val errorText = output(contract, "error").description.toLowerCase

    Vector("captured completely", "registered byte/count measurement",
      "registered canonical validation", "following three cycles", "retained descriptor",
      "artifactavailable/status equivalence", "raw canonical-zero metadata",
      "strictly-smaller candidate byte cost", "private artifact owner")
        .foreach(text => assert(descriptorText.contains(text), text))
    Vector("every source position exactly once", "one request is outstanding",
      "keeps the parsed owner fenced").foreach(text =>
      assert(readText.contains(text), text))
    Vector("exact full tag", "canonical-zero candidate fields", "in-width codes",
      "aggregate bypasscount", "canonical bitwidth").foreach(text =>
      assert(responseText.contains(text), text))
    Vector("exactly one full-tag release", "final reconstructed sample",
      "unavailable input descriptors own no artifact").foreach(text =>
      assert(releaseText.contains(text), text))
    Vector("all addressed responses", "aggregate replay audit",
      "sole transition that permits reconstructed output").foreach(text =>
      assert(decisionText.contains(text), text))
    Vector("block is fully validated before any sample is exposed",
      "raw words copy exactly", "round-to-nearest-ties-to-even")
      .foreach(text => assert(reconstructedText.contains(text), text))
    Vector("aggregate replay mismatch", "never exposes an unvalidated partial block",
      "released exactly once").foreach(text =>
      assert(errorText.contains(text), text))

    assert(output(contract, "read").semantics.boundary ==
      BoundarySemantics.Addressed)
    assert(output(contract, "read").semantics.ordering ==
      OrderingSemantics.ExplicitAddress)
    assert(input(contract, "read_out").semantics.boundary ==
      BoundarySemantics.Addressed)
    assert(output(contract, "release").semantics.boundary ==
      BoundarySemantics.Configuration)
  }

  it should "state the format and arithmetic boundaries without claiming byte parsing or error proof" in {
    val contract =
      Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructor(
        MaxBlockSize)
    val allText = contract.ports.map(_.description).mkString(" ").toLowerCase
    val parameters = contract.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap

    assert(allText.contains("does not parse bol1 bytes"))
    assert(allText.contains("does not prove an original-data error bound"))
    assert(parameters("format") == ScalarFormat.binary32.canonicalName)
    assert(parameters("input-format-boundary") ==
      "binary32-odd-lattice-bol1")
    assert(parameters("internal-candidate-reconstructor") ==
      Binary32OddLatticeCandidateReconstructorContracts.identity.value)
    assert(parameters("max-block-size") == "64")
    assert(parameters("ownership") == "single-private-full-tag-addressed")
  }

  it should "build one truthful native service node and enforce capacity bounds" in {
    val graph =
      Binary32OddLatticeBlockReconstructorAddressedInstanceGraphs.service64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(graph.identity ==
      Binary32OddLatticeBlockReconstructorAddressedInstanceGraphs
        .service64Identity)
    assert(graph.nodeCount == 1)
    assert(graph.edgeCount == 0)
    assert(graph.nativeNodeCount == 1)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey) ==
      Vector("reconstructor64"))

    Seq(0, -1, 65).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructor(
          capacity)
      }
    }
    Seq(1, 2, 63, 64).foreach { capacity =>
      assert(Binary32OddLatticeBlockReconstructorAddressedContracts
        .reconstructor(capacity).maxOutputPerInput.contains(capacity))
    }
  }
}
