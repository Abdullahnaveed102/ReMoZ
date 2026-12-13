/*
 * ReMoZ | manifest | Binary32OddLatticeCandidateReconstructorNativeContractsSpec
 *
 * - Match the physical descriptor, candidate, decision, and reconstructed boundaries
 *   exactly.
 * - Publish a deterministic schema-1.7 exact pipeline contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.binary32proof._
import modularhwcomp.protocol.SampleBeat
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native boundary of the proved odd-lattice candidate inverse. */
class Binary32OddLatticeCandidateReconstructorNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native binary32 odd-lattice candidate reconstructor contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))
  private def bindings(record: PayloadType.Record): Vector[(String, String)] =
    record.parameters.map(binding => binding.name -> binding.value)

  it should "match the physical descriptor, candidate, decision, and reconstructed boundaries exactly" in {
    val descriptorBundle = new Binary32OddLatticeProofDecision(MaxBlockSize)
    val candidateBeat = new Binary32OddLatticeCandidateBeat
    val decisionBundle = new Binary32OddLatticeReconstructionDecision(MaxBlockSize)
    val reconstructedBeat = new SampleBeat(1, 32)

    assert(descriptorBundle.elements.keys.toVector ==
      Vector("step", "base", "scale", "selectionStatus", "candidateAvailable", "tag"))
    assert(descriptorBundle.tag.elements.keys.toVector ==
      Vector("lastBlock", "itemCount", "blockIndex", "frameId"))
    assert(Vector(
      descriptorBundle.step.getWidth,
      descriptorBundle.base.getWidth,
      descriptorBundle.scale.getWidth,
      descriptorBundle.selectionStatus.getWidth,
      descriptorBundle.candidateAvailable.getWidth
    ) == Vector(64, 64, 9, 4, 1))

    assert(candidateBeat.elements.keys.toVector ==
      Vector("frameEnd", "frameStart", "nSamples", "bypass", "bypassBits", "code"))
    assert(Vector(
      candidateBeat.code.getWidth,
      candidateBeat.bypassBits.getWidth,
      candidateBeat.bypass.getWidth,
      candidateBeat.nSamples.getWidth
    ) == Vector(64, 32, 1, 1))

    assert(decisionBundle.elements.keys.toVector ==
      Vector("reconstructionStatus", "reconstructedAvailable", "tag"))
    assert(decisionBundle.tag.elements.keys.toVector ==
      Vector("lastBlock", "itemCount", "blockIndex", "frameId"))
    assert(Vector(
      decisionBundle.reconstructionStatus.getWidth,
      decisionBundle.reconstructedAvailable.getWidth
    ) == Vector(4, 1))

    assert(reconstructedBeat.elements.keys.toVector ==
      Vector("frameEnd", "frameStart", "nSamples", "samples"))
    assert(reconstructedBeat.samples.length == 1)
    assert(reconstructedBeat.samples.head.getWidth == 32)
    assert(reconstructedBeat.nSamples.getWidth == 1)

    val expectedDecision = Vector(
      "block-capacity" -> "64",
      "field-00" -> "reconstruction-status-uint4",
      "field-01" -> "reconstructed-available-uint1",
      "field-02" -> "tag-last-block-uint1",
      "field-03" -> "tag-item-count-uint32",
      "field-04" -> "tag-block-index-uint32",
      "field-05" -> "tag-frame-id-uint16",
      "status-domain" ->
        "success-unsupportedconfig-protocolviolation-arithmeticoverflow-capacityexceeded-malformedstream-errorboundviolation-internalerror"
    ).sortBy(_._1)

    val contract =
      Binary32OddLatticeCandidateReconstructorContracts.reconstructor(MaxBlockSize)
    assert(input(contract, "descriptor").payload ==
      Binary32OddLatticeProofBlockContracts.decision(MaxBlockSize))
    assert(input(contract, "candidate").payload ==
      Binary32OddLatticeProofBlockContracts.candidate(MaxBlockSize))
    assert(output(contract, "decision").payload ==
      Binary32OddLatticeCandidateReconstructorContracts.decision(MaxBlockSize))
    assert(output(contract, "reconstructed").payload ==
      Binary32OddLatticeCandidateReconstructorContracts.reconstructed)

    assert(bindings(Binary32OddLatticeCandidateReconstructorContracts.decision(MaxBlockSize)) ==
      expectedDecision)

    val reconstructedPayload =
      Binary32OddLatticeCandidateReconstructorContracts.reconstructed
    assert(reconstructedPayload.format == ScalarFormat.binary32)
    assert(reconstructedPayload.lanes == 1)
    assert(reconstructedPayload.envelope == ScalarEnvelope.FramedSampleBeat)
  }

  it should "publish a deterministic schema-1.7 exact pipeline contract" in {
    val first = Binary32OddLatticeCandidateReconstructorContracts.reconstructor(MaxBlockSize)
    val second = Binary32OddLatticeCandidateReconstructorContracts.reconstructor(MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 1))
    assert(first.identity == Binary32OddLatticeCandidateReconstructorContracts.identity)
    assert(first.category == ModuleCategory.InterfaceAdapter)
    assert(first.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(first.ports.map(_.name) ==
      Vector("descriptor", "candidate", "decision", "reconstructed"))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.contains(MaxBlockSize))
    assert(first.inverse.isEmpty)
    assert(first.reuseScope == ReuseScope.PipelineRecipe("binary32proof"))
    assert(first.elaborationParameters == ElaborationParameterBinding.canonical(
      "candidate-code-format" -> ScalarFormat.UInt(64).canonicalName,
      "format" -> ScalarFormat.binary32.canonicalName,
      "max-block-size" -> "64"
    ))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "lock descriptor validation, checked reconstruction, exact bypass, and non-codec boundaries" in {
    val contract =
      Binary32OddLatticeCandidateReconstructorContracts.reconstructor(MaxBlockSize)
    val descriptorText = input(contract, "descriptor").description.toLowerCase
    val candidateText = input(contract, "candidate").description.toLowerCase
    val decisionText = output(contract, "decision").description.toLowerCase
    val reconstructedText = output(contract, "reconstructed").description.toLowerCase

    Vector("itemcount must lie in [1,maxblocksize]", "forwarded without consuming candidate beats",
      "descriptor rejection never leaks", "upstream proof-block status artifact", "internalerror")
      .foreach(p => assert(descriptorText.contains(p), p))
    Vector("exactly descriptor.tag.itemcount one-sample candidate beats", "nsamples=1",
      "canonical block-derived markers", "positive odd step",
      "all-bypass success requires the unique canonical descriptor scale=0, base=0, step=1",
      "exact early-terminating checked product plus rne reconstruction")
      .foreach(p => assert(candidateText.contains(p), p))
    Vector("exactly one stable backpressured tagged block decision", "exact early-terminating checked product and binary32 round-to-nearest-ties-to-even reconstruction",
      "drains the commanded extent", "leaks no partial output block")
      .foreach(p => assert(decisionText.contains(p), p))
    Vector("no reconstructed samplebeat becomes visible unless the decision succeeds",
      "exact ieee binary32 stored bits prescribed", "copy their exact stored word unchanged", "not a byte format",
      "not a complete codec", "not a claim about original-data error bounds")
      .foreach(p => assert(reconstructedText.contains(p), p))
  }

  it should "build one truthful native service node for the 64-sample instance" in {
    val service = Binary32OddLatticeCandidateReconstructorInstanceGraphs.service64
      .fold(issues => fail(issues.mkString(", ")), identity)
    assert(service.identity ==
      Binary32OddLatticeCandidateReconstructorInstanceGraphs.service64Identity)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.nativeNodeCount == 1)
    assert(service.isFullyNative)
    assert(service.registry.identities.map(_.instanceKey) == Vector("reconstructor"))
  }

  it should "build a truthful proof-block to reconstructor native graph for the 64-sample instance" in {
    val graph = Binary32OddLatticeCandidateReconstructorInstanceGraphs.proofToReconstructor64
      .fold(issues => fail(issues.mkString(", ")), identity)
    assert(graph.identity ==
      Binary32OddLatticeCandidateReconstructorInstanceGraphs.proofToReconstructor64Identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 2)
    assert(graph.nativeNodeCount == 2)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->${edge.consumer.instanceKey}.${edge.inputName}"
    ).sorted == Vector(
      "proof64.candidate->reconstructor64.candidate",
      "proof64.decision->reconstructor64.descriptor"
    ))
  }
}
