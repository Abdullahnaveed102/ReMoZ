/*
 * ReMoZ | manifest | SparseLookupHuffmanNativeContractsSpec
 *
 * - Publish exact reciprocal 16-bit contracts matching physical IO.
 * - Form a fully native direct bit-stream graph.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  HuffmanCodebookEntryBeat,
  HuffmanCodebookLoadConfig
}
import org.scalatest.flatspec.AnyFlatSpec

/** Strict type, reciprocal, physical-width, and graph coverage. */
class SparseLookupHuffmanNativeContractsSpec extends AnyFlatSpec {
  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name"))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name"))

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity)

  behavior of "sparse-lookup wide-symbol Huffman native contracts"

  it should "publish exact reciprocal 16-bit contracts matching physical IO" in {
    val encoder = MsbHuffmanContracts.huffmanPrefixEncoderSparseLookup(
      symbolBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 16,
      frameIdBits = 16,
      validateCodebook = false)
    val decoder = MsbHuffmanContracts.huffmanPrefixDecoderSparseLookup(
      symbolBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 16,
      frameIdBits = 16,
      validateCodebook = false)

    assert(encoder.inputs.map(_.name) == Vector("cfg", "entry", "in"))
    assert(encoder.outputs.map(_.name) == Vector("out", "error"))
    assert(decoder.inputs.map(_.name) == Vector("cfg", "entry", "in"))
    assert(decoder.outputs.map(_.name) == Vector("out", "error"))
    assert(encoder.category == ModuleCategory.BitstreamEntropy)
    assert(decoder.category == ModuleCategory.BitstreamEntropy)
    assert(encoder.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(decoder.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(encoder.correctness == CorrectnessClass.Exact)
    assert(decoder.correctness == CorrectnessClass.Exact)
    assert(encoder.reuseScope == ReuseScope.GenericPrimitive)
    assert(decoder.reuseScope == ReuseScope.GenericPrimitive)
    assert(encoder.inverse.contains(
      MsbHuffmanContracts.sparseLookupPrefixDecoderIdentity))
    assert(decoder.inverse.contains(
      MsbHuffmanContracts.sparseLookupPrefixEncoderIdentity))
    assert(TypeCompatibility.payload(
      output(encoder, "out").payload,
      input(decoder, "in").payload) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      output(decoder, "out").payload,
      input(encoder, "in").payload) == TypeCompatibility.Direct)
    assert(input(encoder, "entry").payload ==
      input(decoder, "entry").payload)
    assert(parameters(encoder) == parameters(decoder))
    assert(parameters(encoder) == Map(
      "frame-id-bits" -> "16",
      "lookup" -> "sequential-active-entry-scan",
      "max-code-bits" -> "16",
      "max-code-entries" -> "256",
      "max-frame-symbols" -> "256",
      "storage" -> "active-entry-bram",
      "symbol-bits" -> "16",
      "validate-codebook" -> "false"))
    assert(input(encoder, "cfg").description.contains(
      "only active codebook rows"))
    assert(input(decoder, "in").description.contains(
      "scans the active BRAM rows"))

    val cfg = new HuffmanCodebookLoadConfig(256, 256, 16)
    val entry = new HuffmanCodebookEntryBeat(16, 256, 16)
    assert(cfg.frameId.getWidth == 16)
    assert(cfg.symbolCount.getWidth == 9)
    assert(cfg.entryCount.getWidth == 9)
    assert(entry.index.getWidth == 8)
    assert(entry.entry.symbol.getWidth == 16)
    assert(entry.entry.code.getWidth == 16)
    assert(entry.entry.bitLength.getWidth == 5)

    assert(CategoryContractPolicy.validate(encoder).isEmpty)
    assert(CategoryContractPolicy.validate(decoder).isEmpty)
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(encoder), RegistryEntry(decoder))).isRight)
  }

  it should "form a fully native direct bit-stream graph" in {
    val graph = requireGraph(
      MsbHuffmanInstanceGraphs.sparseLookupBitRoundTrip(
        symbolBits = 16,
        maxFrameSymbols = 256,
        maxCodeEntries = 256,
        maxCodeBits = 16,
        frameIdBits = 16,
        validateCodebook = false))
    assert(graph.identity ==
      MsbHuffmanInstanceGraphs.sparseLookupBitRoundTripIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "sparse-prefix-encoder.out->sparse-prefix-decoder.in"))
  }

  it should "retain the dense addressed cap while accepting sparse wide symbols" in {
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(
        16, 256, 256, 16))
    assert(MsbHuffmanContracts.huffmanPrefixEncoderSparseLookup(
      16, 256, 256, 16).identity ==
      MsbHuffmanContracts.sparseLookupPrefixEncoderIdentity)
    assertThrows[IllegalArgumentException](
      MsbHuffmanContracts.huffmanPrefixEncoderSparseLookup(
        7, 64, 129, 16))

    val checked = MsbHuffmanContracts.huffmanPrefixEncoderSparseLookup(
      16, 256, 256, 16, validateCodebook = true)
    val trusted = MsbHuffmanContracts.huffmanPrefixEncoderSparseLookup(
      16, 256, 256, 16, validateCodebook = false)
    assert(TypeCompatibility.payload(
      input(checked, "entry").payload,
      input(trusted, "entry").payload)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }
}
