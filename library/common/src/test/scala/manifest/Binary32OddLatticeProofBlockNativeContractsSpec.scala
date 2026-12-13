/*
 * ReMoZ | manifest | Binary32OddLatticeProofBlockNativeContractsSpec
 *
 * - Match the physical command, raw, decision, and candidate boundaries exactly.
 * - Publish a deterministic schema-1.7 block-transform pipeline contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.binary32proof._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native boundary of the block-atomic proof-gated candidate stage. */
class Binary32OddLatticeProofBlockNativeContractsSpec extends AnyFlatSpec {
  behavior of "native binary32 odd-lattice proof-block contract"

  private val MaxBlockSize = 64
  private val AddressBits = 6

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))
  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )
  private def bindings(record: PayloadType.Record): Vector[(String, String)] =
    record.parameters.map(binding => binding.name -> binding.value)

  it should "match the physical command, raw, decision, and candidate boundaries exactly" in {
    val commandBundle = new Binary32OddLatticeProofCommand(MaxBlockSize)
    val rawReadReq = new Binary32OddLatticeRawReadRequest(MaxBlockSize)
    val rawReadRsp = new Binary32OddLatticeRawReadResponse(MaxBlockSize)
    val decisionBundle = new Binary32OddLatticeProofDecision(MaxBlockSize)
    val candidateBeat = new Binary32OddLatticeCandidateBeat

    assert(commandBundle.elements.keys.toVector ==
      Vector("errorBoundBits", "scaleDecision"))
    assert(commandBundle.scaleDecision.elements.keys.toVector ==
      Vector("scale", "selectionStatus", "candidateAvailable", "tag"))
    assert(commandBundle.scaleDecision.tag.elements.keys.toVector ==
      Vector("lastBlock", "itemCount", "blockIndex", "frameId"))

    assert(rawReadReq.elements.keys.toVector ==
      Vector("position", "tag"))
    assert(rawReadReq.tag.elements.keys.toVector ==
      Vector("lastBlock", "itemCount", "blockIndex", "frameId"))
    assert(Vector(rawReadReq.position.getWidth, rawReadReq.tag.lastBlock.getWidth,
      rawReadReq.tag.itemCount.getWidth, rawReadReq.tag.blockIndex.getWidth,
      rawReadReq.tag.frameId.getWidth) == Vector(AddressBits, 1, 32, 32, 16))

    assert(rawReadRsp.elements.keys.toVector ==
      Vector("storedBits", "position", "tag"))
    assert(rawReadRsp.tag.elements.keys.toVector ==
      Vector("lastBlock", "itemCount", "blockIndex", "frameId"))
    assert(Vector(rawReadRsp.storedBits.getWidth, rawReadRsp.position.getWidth,
      rawReadRsp.tag.lastBlock.getWidth, rawReadRsp.tag.itemCount.getWidth,
      rawReadRsp.tag.blockIndex.getWidth, rawReadRsp.tag.frameId.getWidth) ==
      Vector(32, AddressBits, 1, 32, 32, 16))

    assert(decisionBundle.elements.keys.toVector ==
      Vector("step", "base", "scale", "selectionStatus", "candidateAvailable", "tag"))
    assert(decisionBundle.tag.elements.keys.toVector ==
      Vector("lastBlock", "itemCount", "blockIndex", "frameId"))
    assert(Vector(decisionBundle.step.getWidth, decisionBundle.base.getWidth,
      decisionBundle.scale.getWidth, decisionBundle.selectionStatus.getWidth,
      decisionBundle.candidateAvailable.getWidth) == Vector(64, 64, 9, 4, 1))

    assert(candidateBeat.elements.keys.toVector ==
      Vector("frameEnd", "frameStart", "nSamples", "bypass", "bypassBits", "code"))
    assert(Vector(candidateBeat.code.getWidth, candidateBeat.bypassBits.getWidth,
      candidateBeat.bypass.getWidth, candidateBeat.nSamples.getWidth) ==
      Vector(64, 32, 1, 1))

    val expectedCommand = Vector(
      "block-capacity" -> "64",
      "field-00" -> "error-bound-bits-binary32",
      "field-01" -> "scale-sint9",
      "field-02" -> "selection-status-uint4",
      "field-03" -> "candidate-available-uint1",
      "field-04" -> "tag-last-block-uint1",
      "field-05" -> "tag-item-count-uint32",
      "field-06" -> "tag-block-index-uint32",
      "field-07" -> "tag-frame-id-uint16",
      "item-count-range" -> "one-to-max-block-size",
      "source-decision-schema" -> "binary32-block-scale-decision"
    ).sortBy(_._1)
    val expectedRawReadReq = Vector(
      "address-bits" -> "6",
      "address-kind" -> "source-position",
      "field-00" -> "position-uint6",
      "field-01" -> "tag-last-block-uint1",
      "field-02" -> "tag-item-count-uint32",
      "field-03" -> "tag-block-index-uint32",
      "field-04" -> "tag-frame-id-uint16",
      "format" -> "ieee-binary32",
      "identity" -> "exact-full-block-tag",
      "max-block-size" -> "64",
      "sample-bits" -> "32"
    ).sortBy(_._1)
    val expectedRawReadRsp = Vector(
      "address-bits" -> "6",
      "field-00" -> "stored-bits-ieee-binary32",
      "field-01" -> "position-uint6",
      "field-02" -> "tag-last-block-uint1",
      "field-03" -> "tag-item-count-uint32",
      "field-04" -> "tag-block-index-uint32",
      "field-05" -> "tag-frame-id-uint16",
      "format" -> "ieee-binary32",
      "max-block-size" -> "64",
      "response-order" -> "one-outstanding-request-in-order",
      "sample-bits" -> "32",
      "value-domain" -> "exact-source-stored-pattern"
    ).sortBy(_._1)
    val expectedDecision = Vector(
      "block-capacity" -> "64",
      "candidate-scale-base-step-on-reject" -> "canonical-zero",
      "field-00" -> "step-uint64",
      "field-01" -> "base-sint64",
      "field-02" -> "scale-sint9",
      "field-03" -> "selection-status-uint4",
      "field-04" -> "candidate-available-uint1",
      "field-05" -> "tag-last-block-uint1",
      "field-06" -> "tag-item-count-uint32",
      "field-07" -> "tag-block-index-uint32",
      "field-08" -> "tag-frame-id-uint16",
      "raw-owner" -> "parent-pipeline",
      "status-domain" ->
        "success-unsupportedconfig-protocolviolation-arithmeticoverflow-capacityexceeded-malformedstream-errorboundviolation-internalerror"
    ).sortBy(_._1)

    val contract = Binary32OddLatticeProofBlockContracts.block(MaxBlockSize)
    assert(bindings(Binary32OddLatticeProofBlockContracts.command(MaxBlockSize)) ==
      expectedCommand)
    assert(bindings(Binary32OddLatticeProofBlockContracts.rawReadRequest(MaxBlockSize)) ==
      expectedRawReadReq)
    assert(bindings(Binary32OddLatticeProofBlockContracts.rawReadResponse(MaxBlockSize)) ==
      expectedRawReadRsp)
    assert(Binary32OddLatticeProofBlockContracts.rawReadRequest(MaxBlockSize) ==
      RawBlockArtifactStoreContracts.readRequest(
        ScalarFormat.binary32, MaxBlockSize))
    assert(Binary32OddLatticeProofBlockContracts.rawReadResponse(MaxBlockSize) ==
      RawBlockArtifactStoreContracts.readResponse(
        ScalarFormat.binary32, MaxBlockSize))
    assert(bindings(Binary32OddLatticeProofBlockContracts.decision(MaxBlockSize)) ==
      expectedDecision)

    assert(input(contract, "command").payload ==
      Binary32OddLatticeProofBlockContracts.command(MaxBlockSize))
    assert(input(contract, "scaled_in").payload ==
      FramedBinary32BlockScaledInt64Contracts.scaledRecord(MaxBlockSize))
    assert(output(contract, "raw_read").payload ==
      Binary32OddLatticeProofBlockContracts.rawReadRequest(MaxBlockSize))
    assert(input(contract, "raw_response").payload ==
      Binary32OddLatticeProofBlockContracts.rawReadResponse(MaxBlockSize))
    assert(output(contract, "decision").payload ==
      Binary32OddLatticeProofBlockContracts.decision(MaxBlockSize))
    assert(output(contract, "candidate").payload ==
      Binary32OddLatticeProofBlockContracts.candidate(MaxBlockSize))

    val candidatePayload = Binary32OddLatticeProofBlockContracts.candidate(MaxBlockSize)
    assert(candidatePayload.laneFields == Vector(
      NumericRecordField("code", ScalarFormat.UInt(64)),
      NumericRecordField("bypass_bits", ScalarFormat.binary32),
      NumericRecordField("bypass", ScalarFormat.UInt(1))
    ))
    assert(candidatePayload.parameters.map(binding => binding.name -> binding.value) ==
      Vector(
        "block-capacity" -> "64",
        "candidate-domain" -> "format-neutral-proof-gated",
        "numeric-code-domain" -> "unsigned-odd-lattice-index",
        "raw-fallback-owner" -> "parent-pipeline"
      ))
  }

  it should "publish a deterministic schema-1.7 block-transform pipeline contract" in {
    val first = Binary32OddLatticeProofBlockContracts.block(MaxBlockSize)
    val second = Binary32OddLatticeProofBlockContracts.block(MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 1))
    assert(first.identity == Binary32OddLatticeProofBlockContracts.identity)
    assert(first.category == ModuleCategory.ProtocolController)
    assert(first.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(first.ports.map(_.name) ==
      Vector("command", "scaled_in", "raw_read", "raw_response", "decision", "candidate"))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness ==
      CorrectnessClass.AbsoluteErrorBound(
        "error_bound_bits on successful proved numeric positions"))
    assert(first.maxOutputPerInput.contains(MaxBlockSize))
    assert(first.inverse.isEmpty)
    assert(first.reuseScope == ReuseScope.PipelineRecipe("binary32proof"))
    assert(first.elaborationParameters == ElaborationParameterBinding.canonical(
      "candidate-code-format" -> ScalarFormat.UInt(64).canonicalName,
      "format" -> ScalarFormat.binary32.canonicalName,
      "max-block-size" -> "64",
      "scaled-format" -> ScalarFormat.SInt(64).canonicalName
    ))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "lock command validation, raw provenance, proof gating, and non-codec boundaries" in {
    val contract = Binary32OddLatticeProofBlockContracts.block(MaxBlockSize)
    val commandText = input(contract, "command").description.toLowerCase
    val scaledText = input(contract, "scaled_in").description.toLowerCase
    val rawReqText = output(contract, "raw_read").description.toLowerCase
    val rawRspText = input(contract, "raw_response").description.toLowerCase
    val decisionText = output(contract, "decision").description.toLowerCase
    val candidateText = output(contract, "candidate").description.toLowerCase

    Vector("candidateavailable must equal success", "unsupportedconfig",
      "drains exactly tag.itemcount scaled beats").foreach(p =>
      assert(commandText.contains(p), p))
    Vector("nsamples=1", "bypass beats must have scaled_value=0",
      "numeric beats must have bypass_bits=0", "drained before any reject decision")
      .foreach(p => assert(scaledText.contains(p), p))
    Vector("one parent-owned addressed request", "bypass positions never issue a raw read",
      "strictly in-order").foreach(p => assert(rawReqText.contains(p), p))
    Vector("must match the outstanding request exactly", "protocolviolation",
      "internalerror").foreach(p => assert(rawRspText.contains(p), p))
    Vector("source-image identity check", "exact absolute-error proof",
      "positive odd step", "all-bypass success publishes the unique canonical descriptor",
      "canonical-zero scale/base/step", "errorboundviolation", "parent remains the sole owner of raw fallback")
      .foreach(p => assert(decisionText.contains(p), p))
    Vector("no candidate beat is visible unless the decision succeeds",
      "format-neutral", "not a byte stream", "not a complete codec",
      "not a claim about throughput").foreach(p =>
      assert(candidateText.contains(p), p))
  }

  it should "build one truthful native service node for the 64-sample instance" in {
    val first = Binary32OddLatticeProofBlockInstanceGraphs.service64
      .fold(issues => fail(issues.mkString(", ")), identity)
    val second = Binary32OddLatticeProofBlockInstanceGraphs.service64
      .fold(issues => fail(issues.mkString(", ")), identity)

    assert(first.identity == Binary32OddLatticeProofBlockInstanceGraphs.service64Identity)
    assert(first.nodeCount == 1)
    assert(first.edgeCount == 0)
    assert(first.nativeNodeCount == 1)
    assert(first.isFullyNative)
    assert(first.registry.identities.map(_.instanceKey) == Vector("proofblock"))
    assert(first.registry.identities == second.registry.identities)
    assert(first.edges == second.edges)
  }

  it should "connect only the two native addressed-read edges to the raw owner" in {
    val graph = Binary32OddLatticeProofBlockInstanceGraphs.rawStoreToProof64
      .fold(issues => fail(issues.mkString(", ")), identity)

    assert(graph.identity ==
      Binary32OddLatticeProofBlockInstanceGraphs.rawStoreToProof64Identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 2)
    assert(graph.nativeNodeCount == 2)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey) ==
      Vector("proof64", "rawstore64"))
    assert(graph.edges.map(edge =>
      edge.outputName -> edge.inputName).toSet == Set(
      "raw_read" -> "read",
      "read_out" -> "raw_response"
    ))
  }

  it should "reject fake direct child wiring that omits retained joins and parent control" in {
    val decoder = entry("decoder", PositiveBinary32ErrorBoundDecoderContracts.decoder)
    val deriver = entry("deriver", Binary32OddLatticeRadiusDeriverContracts.deriver)
    val quantizer = entry("quantizer", IterativeCheckedOddLatticeQuantizerContracts.quantizer)
    val rne = entry("rne", Signed64DyadicToBinary32RneContracts.converter)
    val checker = entry("checker", Binary32ExactAbsoluteErrorCheckerContracts.checker)
    val graphId = ModuleIdentity.requireValid(
      "modularhwcomp.composition.invalid-binary32-proof-direct-wiring"
    )
    val result = ModuleInstanceGraph.build(
      graphId,
      Vector(decoder, deriver, quantizer, rne, checker),
      Vector(
        ModuleInstanceEdge(decoder.identity, "out", deriver.identity, "in"),
        ModuleInstanceEdge(quantizer.identity, "out", rne.identity, "in"),
        ModuleInstanceEdge(rne.identity, "out", checker.identity, "in")
      )
    )
    assert(result.isLeft)
    val issues = result.left.toOption.get
    assert(issues.count(_.code == "invalid-edge") == 3)
    assert(issues.exists(_.message.contains("decoder.out -> deriver.in")))
    assert(issues.exists(_.message.contains("quantizer.out -> rne.in")))
    assert(issues.exists(_.message.contains("rne.out -> checker.in")))
  }
}
