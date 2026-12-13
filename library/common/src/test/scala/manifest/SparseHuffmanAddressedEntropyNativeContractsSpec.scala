/*
 * ReMoZ | manifest | SparseHuffmanAddressedEntropyNativeContractsSpec
 *
 * - Declare the exact physical ports, category, and reservation policy.
 * - Match all five store channels without allowing request crosswires.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the addressed counter and the explicit store/read-client graph. */
class SparseHuffmanAddressedEntropyNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "SparseHuffmanEntropyBitCountAddressed native contract"

  private def port(contract: ModuleContract, name: String): PortContract =
    contract.ports.find(_.name == name).getOrElse(
      fail("missing port " + name))

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      issue.code + ": " + issue.message).mkString("; ")),
    identity
  )

  private val counter =
    SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16
    )

  private val store =
    SparseHuffmanAddressedStorageContracts.addressedStore(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16,
      useExplicitBlockRam = true
    )

  it should "declare the exact physical ports, category, and reservation policy" in {
    assert(counter.identity ==
      SparseHuffmanAddressedEntropyContracts.counterIdentity)
    assert(counter.category == ModuleCategory.BitstreamEntropy)
    assert(counter.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(counter.stateScope == StateScope.Frame)
    assert(counter.stallBehavior == StallBehavior.InternallyReserved)
    assert(counter.correctness == CorrectnessClass.Exact)
    assert(counter.maxOutputPerInput.contains(1))
    assert(counter.inverse.isEmpty)
    assert(counter.reuseScope == ReuseScope.GenericPrimitive)
    assert(counter.inputs.map(_.name) == Vector(
      "descriptor", "histogram_in", "codebook_in"))
    assert(counter.outputs.map(_.name) == Vector(
      "histogram_read", "codebook_read", "out", "error", "busy"))
    assert(CategoryContractPolicy.validate(counter).isEmpty)
    assert(parameters(counter) == Map(
      "frame-id-bits" -> "16",
      "max-code-bits" -> "127",
      "max-code-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "metadata-bits" -> "32",
      "symbol-bits" -> "7"
    ))
  }

  it should "match all five store channels without allowing request crosswires" in {
    assert(port(store, "descriptor").payload ==
      port(counter, "descriptor").payload)
    assert(port(counter, "histogram_read").payload ==
      port(store, "histogram_read").payload)
    assert(port(store, "histogram_out").payload ==
      port(counter, "histogram_in").payload)
    assert(port(counter, "codebook_read").payload ==
      port(store, "codebook_read").payload)
    assert(port(store, "codebook_out").payload ==
      port(counter, "codebook_in").payload)

    assert(TypeCompatibility.payload(
      port(counter, "histogram_read").payload,
      port(store, "codebook_read").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(port(counter, "out").payload ==
      SparseEntropyCostContracts.entropyBitCountResult(
        7, 4096, 128, 127, 16))
    assert(!counter.ports.exists(_.name == "release"))
  }

  it should "lock independent requests, exact accumulation, and drain recovery" in {
    val request = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val response = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.InOrder
    )
    assert(port(counter, "histogram_read").semantics == request)
    assert(port(counter, "codebook_read").semantics == request)
    assert(port(counter, "histogram_in").semantics == response)
    assert(port(counter, "codebook_in").semantics == response)
    assert(port(counter, "histogram_read").description.contains(
      "independently held"))
    assert(port(counter, "out").description.contains(
      "no same-edge replacement"))
    assert(port(counter, "error").description.contains(
      "exactly one error pulse"))
    assert(port(counter, "busy").description.contains(
      "draining accepted peer responses"))
    assert(port(counter, "codebook_in").description.contains(
      "prefix-freeness is not required"))
  }

  it should "build the fully native two-node five-edge addressed scan" in {
    val graph = requireGraph(
      SparseHuffmanAddressedEntropyInstanceGraphs.addressedEntropyScan(
        symbolBits = 7,
        maxFrameSymbols = 4096,
        maxCodeEntries = 128,
        maxCodeBits = 127,
        metadataBits = 32,
        frameIdBits = 16,
        useExplicitBlockRam = true
      )
    )
    assert(graph.identity ==
      SparseHuffmanAddressedEntropyInstanceGraphs.addressedEntropyScanIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 5)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("artifact-store", "entropy-counter"))
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName) == Vector(
      "artifact-store.descriptor->entropy-counter.descriptor",
      "entropy-counter.histogram_read->artifact-store.histogram_read",
      "artifact-store.histogram_out->entropy-counter.histogram_in",
      "entropy-counter.codebook_read->artifact-store.codebook_read",
      "artifact-store.codebook_out->entropy-counter.codebook_in"
    ))
  }

  it should "reject unsafe products and make capacity changes incompatible" in {
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        7, 4096, 1, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        2, 4096, 8, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        7, Int.MaxValue, 128, 127))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        7, 4096, 128, Int.MaxValue))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        7, 4096, 128, 127, metadataBits = 0))
    assertThrows[IllegalArgumentException](
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        7, 4096, 128, 127, frameIdBits = 0))

    val smaller =
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        7, 64, 32, 31, metadataBits = 32, frameIdBits = 16)
    assert(TypeCompatibility.payload(
      port(counter, "descriptor").payload,
      port(smaller, "descriptor").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }
}
