/*
 * ReMoZ | manifest | SparseWideHuffmanArtifactNativeContractsSpec
 *
 * - Publish an active-row UInt16 prefix client.
 * - Publish a scheduler with exact child-compatible ports.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the active-row wide-symbol clients to native artifact-store types. */
class SparseWideHuffmanArtifactNativeContractsSpec extends AnyFlatSpec {
  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name"))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name"))

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity)

  private val parameters = (
    16, 256, 256, 16, 256, 16)

  behavior of "sparse wide-Huffman native artifact contracts"

  it should "publish an active-row UInt16 prefix client" in {
    val client = SparseWideHuffmanArtifactContracts.prefixEncoderReadClient(
      symbolBits = parameters._1,
      maxFrameSymbols = parameters._2,
      maxCodeEntries = parameters._3,
      maxCodeBits = parameters._4,
      metadataBits = parameters._5,
      frameIdBits = parameters._6,
      validateCodebook = true)
    assert(client.identity ==
      SparseWideHuffmanArtifactContracts.prefixClientIdentity)
    assert(client.category == ModuleCategory.BitstreamEntropy)
    assert(client.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(client.reuseScope == ReuseScope.GenericPrimitive)
    assert(client.correctness == CorrectnessClass.Exact)
    assert(client.maxOutputPerInput.contains(16))
    assert(client.ports.map(_.name) == Vector(
      "descriptor", "codebook_in", "in", "codebook_read", "out",
      "error", "busy"))
    val bindings = client.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap
    assert(bindings("lookup") == "sequential-active-entry-scan")
    assert(bindings("storage") == "active-entry-bram")
    assert(bindings("symbol-bits") == "16")
    assert(CategoryContractPolicy.validate(client).isEmpty,
      CategoryContractPolicy.validate(client).mkString("; "))
  }

  it should "publish a scheduler with exact child-compatible ports" in {
    val scheduler = SparseWideHuffmanArtifactContracts.scheduler(
      16, 256, 256, 16, 256, 16,
      validateTreeTraversal = true,
      validateCodebook = true)
    val counter =
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        16, 256, 256, 16, 256, 16)
    val traversal =
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        16, 256, 256, 256, 16, validateTraversal = true)
    val prefix = SparseWideHuffmanArtifactContracts.prefixEncoderReadClient(
      16, 256, 256, 16, 256, 16, validateCodebook = true)

    assert(scheduler.identity ==
      SparseWideHuffmanArtifactContracts.schedulerIdentity)
    assert(scheduler.category == ModuleCategory.ProtocolController)
    assert(scheduler.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(scheduler.reuseScope == ReuseScope.GenericPrimitive)
    assert(scheduler.correctness == CorrectnessClass.Exact)
    assert(scheduler.ports.map(_.name) == Vector(
      "descriptor", "histogram_read", "histogram_in", "codebook_read",
      "codebook_in", "tree_read", "tree_in", "entropy", "reuse", "tree",
      "symbols", "bits", "complete", "error", "busy"))
    assert(input(scheduler, "descriptor").payload ==
      input(counter, "descriptor").payload)
    assert(output(scheduler, "histogram_read").payload ==
      output(counter, "histogram_read").payload)
    assert(input(scheduler, "codebook_in").payload ==
      input(prefix, "codebook_in").payload)
    assert(output(scheduler, "tree_read").payload ==
      output(traversal, "tree_read").payload)
    assert(input(scheduler, "symbols").payload == input(prefix, "in").payload)
    assert(output(scheduler, "bits").payload == output(prefix, "out").payload)
    assert(CategoryContractPolicy.validate(scheduler).isEmpty,
      CategoryContractPolicy.validate(scheduler).mkString("; "))
  }

  it should "form a fully native checked shared-store graph" in {
    val graph = requireGraph(
      SparseWideHuffmanArtifactInstanceGraphs.checkedSharedStore(
        symbolBits = 16,
        maxFrameSymbols = 256,
        maxCodeEntries = 256,
        maxCodeBits = 16,
        metadataBits = 256,
        frameIdBits = 16,
        useExplicitBlockRam = true))
    assert(graph.identity ==
      SparseWideHuffmanArtifactInstanceGraphs.checkedSharedStoreIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 7)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    val contracts = graph.registry.identities.flatMap(identity =>
      graph.registry.entry(identity).map(_.contract))
    val registry = ModuleRegistry.build(contracts.map(RegistryEntry(_)))
    assert(registry.isRight,
      registry.left.toOption.getOrElse(Vector.empty).mkString("; "))
  }

  it should "publish a directly compatible coherent-producer variant" in {
    val scheduler = SparseWideHuffmanArtifactContracts.scheduler(
      16, 256, 256, 16, 265, 16,
      validateTreeTraversal = false,
      validateCodebook = false,
      trustCoherentProducer = true)
    val store =
      StreamedSparseHuffmanContracts
        .sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
          16, 256, 256, 16, 265, 16)
    assert(input(scheduler, "descriptor").payload ==
      output(store, "descriptor").payload)
    assert(input(scheduler, "histogram_in").payload ==
      output(store, "histogram_out").payload)
    assert(input(scheduler, "codebook_in").payload ==
      output(store, "codebook_out").payload)
    assert(input(scheduler, "tree_in").payload ==
      output(store, "tree_out").payload)
    assert(scheduler.elaborationParameters.exists(binding =>
      binding.name == "trust-coherent-producer" && binding.value == "true"))
  }

  it should "reject impossible symbol alphabets before publication" in {
    assertThrows[IllegalArgumentException](
      SparseWideHuffmanArtifactContracts.scheduler(
        symbolBits = 7,
        maxFrameSymbols = 256,
        maxCodeEntries = 256,
        maxCodeBits = 16))
  }
}
