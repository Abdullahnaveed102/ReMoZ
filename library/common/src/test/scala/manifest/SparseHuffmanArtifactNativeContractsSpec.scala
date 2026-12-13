/*
 * ReMoZ | manifest | SparseHuffmanArtifactNativeContractsSpec
 *
 * - Declare the exact unchecked and validated sparse-histogram boundaries.
 * - Declare the exact creation-order tree and validation modes.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Contract-level regression for the whole-frame sparse-Huffman artifact path.
  *
  * These tests deliberately distinguish the builder's leaves-first,
  * creation-order tree from the forward-child streamed decoder grammar.
  */
class SparseHuffmanArtifactNativeContractsSpec extends AnyFlatSpec {
  behavior of "native sparse-Huffman artifact contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name")
    )

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name")
    )

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val frameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val unorderedFrameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.Unordered
  )

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

  it should "declare the exact unchecked and validated sparse-histogram boundaries" in {
    val validator = SparseHuffmanArtifactContracts.histogramRecordValidator(
      symbolBits = 8,
      maxFrameSymbols = 64,
      maxCodeEntries = 16,
      frameIdBits = 12
    )
    val unchecked = record(
      SparseHuffmanArtifactContracts.sparseHistogramSchema,
      "active-entry-frequency" -> "nonzero",
      "active-entry-layout" -> "active-prefix",
      "active-entry-order" -> "strict-symbol-ascending",
      "entry-count-bits" -> "5",
      "frame-id-bits" -> "12",
      "frequency-bits" -> "7",
      "frequency-sum-rule" -> "equals-symbol-count",
      "inactive-entry-layout" -> "all-zero",
      "max-code-entries" -> "16",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "8",
      "symbol-count-bits" -> "7",
      "validation" -> SparseHuffmanArtifactContracts.uncheckedHistogram
    )
    val validated = record(
      SparseHuffmanArtifactContracts.sparseHistogramSchema,
      "active-entry-frequency" -> "nonzero",
      "active-entry-layout" -> "active-prefix",
      "active-entry-order" -> "strict-symbol-ascending",
      "entry-count-bits" -> "5",
      "frame-id-bits" -> "12",
      "frequency-bits" -> "7",
      "frequency-sum-rule" -> "equals-symbol-count",
      "inactive-entry-layout" -> "all-zero",
      "max-code-entries" -> "16",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "8",
      "symbol-count-bits" -> "7",
      "validation" -> SparseHuffmanArtifactContracts.validatedHistogram
    )

    assert(validator.inputs.map(_.name) == Vector("in"))
    assert(validator.outputs.map(_.name) == Vector("out", "error"))
    assert(input(validator, "in").payload == unchecked)
    assert(output(validator, "out").payload == validated)
    assert(output(validator, "error").payload == errorPayload)
    assert(input(validator, "in").semantics == frameData)
    assert(output(validator, "out").semantics == frameData)
    assert(output(validator, "error").semantics == frameError)
    assert(parameters(validator) == Map(
      "frame-id-bits" -> "12",
      "max-code-entries" -> "16",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "8"
    ))
    assert(input(validator, "in").description.contains(
      "never forwarded"))
    assert(output(validator, "out").description.contains(
      "exactly maxCodeEntries"))
    assert(output(validator, "error").description.contains(
      "delayed one-cycle MalformedStream"))
  }

  it should "declare the exact creation-order tree and validation modes" in {
    val checked = SparseHuffmanArtifactContracts.iterativeTreeBuilder(
      8, 64, 16, frameIdBits = 12, validateInput = true)
    val trusted = SparseHuffmanArtifactContracts.iterativeTreeBuilder(
      8, 64, 16, frameIdBits = 12, validateInput = false)
    val tree = record(
      SparseHuffmanArtifactContracts.creationOrderTreeSchema,
      "child-index-rule" -> "less-than-parent",
      "frame-id-bits" -> "12",
      "inactive-node-layout" -> "all-zero",
      "internal-node-layout" -> "creation-order-after-leaves",
      "leaf-layout" -> "sorted-symbol-active-prefix",
      "max-code-entries" -> "16",
      "max-frame-symbols" -> "64",
      "max-nodes" -> "31",
      "node-count-bits" -> "5",
      "node-index-bits" -> "5",
      "node-left-index-bits" -> "5",
      "node-left-valid-bits" -> "1",
      "node-right-index-bits" -> "5",
      "node-right-valid-bits" -> "1",
      "node-terminal-bits" -> "1",
      "root-layout" -> "last-active-node",
      "state-num-bits" -> "9",
      "state-num-rule" -> "symbol-range-plus-two",
      "symbol-bits" -> "8",
      "symbol-count-bits" -> "7",
      "symbol-offset-rule" -> "first-leaf-symbol",
      "tie-break" -> "frequency-then-creation-index",
      "topology" -> "deterministic-full-binary"
    )

    assert(checked.inputs.map(_.name) == Vector("in"))
    assert(checked.outputs.map(_.name) == Vector("out", "error"))
    assert(input(checked, "in").payload ==
      SparseHuffmanArtifactContracts.sparseHistogram(
        8, 64, 16, 12, SparseHuffmanArtifactContracts.uncheckedHistogram))
    assert(input(trusted, "in").payload ==
      SparseHuffmanArtifactContracts.sparseHistogram(
        8, 64, 16, 12, SparseHuffmanArtifactContracts.validatedHistogram))
    assert(output(checked, "out").payload == tree)
    assert(output(trusted, "out").payload == tree)
    assert(input(checked, "in").semantics == frameData)
    assert(output(checked, "out").semantics == frameData)
    assert(output(checked, "error").semantics == frameError)
    assert(parameters(checked)("validate-input") == "true")
    assert(parameters(trusted)("validate-input") == "false")
    assert(input(trusted, "in").description.contains(
      "safe only behind a contract-compatible validator"))
    assert(output(checked, "out").description.contains(
      "frequency, creation-index"))

    val checkedIdentity =
      ModuleInstanceIdentity.requireForContract("tree", checked)
    val trustedIdentity =
      ModuleInstanceIdentity.requireForContract("tree", trusted)
    assert(checkedIdentity.module == trustedIdentity.module)
    assert(checkedIdentity.parameterSet != trustedIdentity.parameterSet)
  }

  it should "declare the parent-table and atomic artifact boundaries honestly" in {
    val parent = SparseHuffmanArtifactContracts.parentTableCodebook(
      8, 64, 16, maxCodeBits = 9, frameIdBits = 12,
      validateInput = true)
    val artifact = SparseHuffmanArtifactContracts.validatedArtifactBuilder(
      8, 64, 16, maxCodeBits = 9, frameIdBits = 12,
      useParentTableConverter = true,
      trustCanonicalHistogram = false)
    val trustedArtifact =
      SparseHuffmanArtifactContracts.validatedArtifactBuilder(
        8, 64, 16, maxCodeBits = 15, frameIdBits = 12,
        useParentTableConverter = false,
        trustCanonicalHistogram = true)
    val tree = SparseHuffmanArtifactContracts.creationOrderTree(8, 64, 16, 12)
    val codebook = MsbHuffmanContracts.huffmanCodebook(
      8, 64, 16, 9, frameIdBits = 12)

    assert(parent.inputs.map(_.name) == Vector("in"))
    assert(parent.outputs.map(_.name) == Vector("out", "error"))
    assert(input(parent, "in").payload == tree)
    assert(output(parent, "out").payload == codebook)
    assert(output(parent, "error").payload == errorPayload)
    assert(input(parent, "in").semantics == frameData)
    assert(output(parent, "out").semantics == frameData)
    assert(output(parent, "error").semantics == frameError)
    assert(parameters(parent) == Map(
      "frame-id-bits" -> "12",
      "max-code-bits" -> "9",
      "max-code-entries" -> "16",
      "max-frame-symbols" -> "64",
      "symbol-bits" -> "8",
      "validate-input" -> "true"
    ))
    assert(input(parent, "in").description.contains(
      "do not replace the unique-parent"))
    assert(output(parent, "out").description.contains(
      "one-symbol case uses code zero"))
    assert(output(parent, "error").description.contains(
      "no partial codebook"))

    assert(artifact.inputs.map(_.name) == Vector("in"))
    assert(artifact.outputs.map(_.name) == Vector("codebook", "tree", "error"))
    assert(input(artifact, "in").payload ==
      SparseHuffmanArtifactContracts.sparseHistogram(
        8, 64, 16, 12, SparseHuffmanArtifactContracts.uncheckedHistogram))
    assert(input(trustedArtifact, "in").payload ==
      SparseHuffmanArtifactContracts.sparseHistogram(
        8, 64, 16, 12, SparseHuffmanArtifactContracts.validatedHistogram))
    assert(output(artifact, "codebook").payload == codebook)
    assert(output(artifact, "tree").payload == tree)
    assert(output(artifact, "error").payload == errorPayload)
    assert(output(artifact, "codebook").semantics == frameData)
    assert(output(artifact, "tree").semantics == frameData)
    assert(output(artifact, "error").semantics == unorderedFrameError)
    assert(parameters(artifact)("use-parent-table-converter") == "true")
    assert(parameters(artifact)("trust-canonical-histogram") == "false")
    assert(parameters(trustedArtifact)("use-parent-table-converter") == "false")
    assert(parameters(trustedArtifact)("trust-canonical-histogram") == "true")
    assert(output(artifact, "tree").description.contains(
      "tree.ready must participate"))
    assert(output(artifact, "error").description.contains(
      "report out of input order"))
    assert(output(artifact, "error").description.contains(
      "without rollback"))

    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.validatedArtifactBuilder(
        8, 64, 16, maxCodeBits = 9, frameIdBits = 12,
        useParentTableConverter = false,
        trustCanonicalHistogram = true))
    assert(parameters(artifact)("max-code-bits") == "9")
    assert(parameters(trustedArtifact)("max-code-bits") == "15")


    val artifactIdentity =
      ModuleInstanceIdentity.requireForContract("artifact", artifact)
    val trustedIdentity =
      ModuleInstanceIdentity.requireForContract("artifact", trustedArtifact)
    assert(artifactIdentity.module == trustedIdentity.module)
    assert(artifactIdentity.parameterSet != trustedIdentity.parameterSet)

    val prefixEncoder = MsbHuffmanContracts.huffmanPrefixEncoder(
      8, 64, 16, 9, frameIdBits = 12)
    assert(output(parent, "out").payload ==
      input(prefixEncoder, "codebook").payload)
  }

  it should "satisfy category policy while leaving non-invertible build stages open" in {
    val validator = SparseHuffmanArtifactContracts.histogramRecordValidator(
      8, 64, 16, 12)
    val treeBuilder = SparseHuffmanArtifactContracts.iterativeTreeBuilder(
      8, 64, 16, 12, validateInput = false)
    val parent = SparseHuffmanArtifactContracts.parentTableCodebook(
      8, 64, 16, 9, 12, validateInput = false)
    val artifact = SparseHuffmanArtifactContracts.validatedArtifactBuilder(
      8, 64, 16, 9, 12,
      useParentTableConverter = true,
      trustCanonicalHistogram = false)
    val contracts = Vector(validator, treeBuilder, parent, artifact)

    contracts.foreach { contract =>
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}")
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.inverse.isEmpty)
      assert(contract.legacy.isEmpty)
    }
    assert(validator.correctness == CorrectnessClass.Exact)
    assert(treeBuilder.correctness == CorrectnessClass.Structural)
    assert(parent.correctness == CorrectnessClass.Structural)
    assert(artifact.correctness == CorrectnessClass.Structural)
    assert(validator.maxOutputPerInput.contains(1))
    assert(treeBuilder.maxOutputPerInput.contains(1))
    assert(parent.maxOutputPerInput.contains(1))
    assert(artifact.maxOutputPerInput.contains(2))
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }

  it should "connect only matching validation provenance and bounded shapes" in {
    val validator = SparseHuffmanArtifactContracts.histogramRecordValidator(
      8, 64, 16, 12)
    val trustedTree = SparseHuffmanArtifactContracts.iterativeTreeBuilder(
      8, 64, 16, 12, validateInput = false)
    val checkedTree = SparseHuffmanArtifactContracts.iterativeTreeBuilder(
      8, 64, 16, 12, validateInput = true)
    val parent = SparseHuffmanArtifactContracts.parentTableCodebook(
      8, 64, 16, 9, 12, validateInput = false)

    assert(TypeCompatibility.ports(
      output(validator, "out"), input(trustedTree, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(trustedTree, "out"), input(parent, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(validator, "out"), input(checkedTree, "in"))
      .isInstanceOf[TypeCompatibility.Incompatible])

    val changedCapacity = SparseHuffmanArtifactContracts.iterativeTreeBuilder(
      8, 64, 8, 12, validateInput = false)
    val changedFrameId = SparseHuffmanArtifactContracts.iterativeTreeBuilder(
      8, 64, 16, 13, validateInput = false)
    Vector(changedCapacity, changedFrameId).foreach { consumer =>
      assert(TypeCompatibility.ports(
        output(validator, "out"), input(consumer, "in"))
        .isInstanceOf[TypeCompatibility.Incompatible])
    }

    val badValidator = entry("validator", validator)
    val badTree = entry("tree", checkedTree)
    val result = ModuleInstanceGraph.build(
      SparseHuffmanArtifactInstanceGraphs.validatedTreeToCodebookIdentity,
      Vector(badValidator, badTree),
      Vector(ModuleInstanceEdge(
        badValidator.identity, "out", badTree.identity, "in"))
    )
    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" &&
        issue.message.contains("record parameter mismatch"))))
  }

  it should "build the fully native three-stage validation and artifact graph" in {
    val graph = requireGraph(
      SparseHuffmanArtifactInstanceGraphs.validatedTreeToCodebook(
        symbolBits = 8,
        maxFrameSymbols = 64,
        maxCodeEntries = 16,
        maxCodeBits = 9,
        frameIdBits = 12
      )
    )

    assert(graph.identity ==
      SparseHuffmanArtifactInstanceGraphs.validatedTreeToCodebookIdentity)
    assert(graph.nodeCount == 3)
    assert(graph.edgeCount == 2)
    assert(graph.nativeNodeCount == 3)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet == Set(
      "histogram-validator", "tree-builder", "parent-table"))
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "histogram-validator.out->tree-builder.in",
      "tree-builder.out->parent-table.in"
    ))

    val entries = graph.registry.identities.map(identity =>
      identity.instanceKey -> graph.registry.entry(identity).get.contract).toMap
    assert(parameters(entries("tree-builder"))("validate-input") == "false")
    assert(parameters(entries("parent-table"))("validate-input") == "false")
  }

  it should "reject the creation-order tree at the streamed forward-child boundary" in {
    val creationOrder = SparseHuffmanArtifactContracts.creationOrderTree(
      8, 64, 16, frameIdBits = 12)
    val streamedForward = MsbHuffmanContracts.treeNodeFrame(
      symbolBits = 8, maxNodes = 31)
    val compatibility = TypeCompatibility.payload(creationOrder, streamedForward)

    assert(compatibility.isInstanceOf[TypeCompatibility.Incompatible])
    assert(compatibility.asInstanceOf[TypeCompatibility.Incompatible]
      .reason.contains("record schema mismatch"))
    assert(creationOrder.schemaIdentity ==
      SparseHuffmanArtifactContracts.creationOrderTreeSchema)
    assert(streamedForward.schemaIdentity ==
      MsbHuffmanContracts.treeNodeFrameSchema)
  }

  it should "derive bounded widths and reject illegal or overflowing elaborations" in {
    assert(SparseHuffmanArtifactContracts.treeNodeCapacity(1) == 1)
    assert(SparseHuffmanArtifactContracts.treeNodeCapacity(16) == 31)

    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.treeNodeCapacity(0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.treeNodeCapacity(Int.MaxValue / 2 + 1))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.histogramRecordValidator(0, 64, 16))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.histogramRecordValidator(8, 0, 16))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.histogramRecordValidator(8, 64, 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.histogramRecordValidator(8, 8, 9))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.histogramRecordValidator(2, 64, 5))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.histogramRecordValidator(
        8, 64, 16, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.histogramRecordValidator(
        8, Int.MaxValue, 16))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.histogramRecordValidator(
        Int.MaxValue, 64, 16))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.sparseHistogram(
        8, 64, 16, 12, validation = "assumed-valid"))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.parentTableCodebook(
        8, 64, 16, maxCodeBits = 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactContracts.parentTableCodebook(
        8, 64, 16, maxCodeBits = Int.MaxValue))
    assertThrows[IllegalArgumentException](
      SparseHuffmanArtifactInstanceGraphs.validatedTreeToCodebook(
        8, 64, 16, maxCodeBits = 0))
  }
}
