/*
 * ReMoZ | manifest | Ccsds121UInt16CodecNativeContractsSpec
 *
 * - Publish reciprocal exact profile contracts.
 * - Freeze UInt16, J64, RSI1, and physical stream payloads.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Freezes the public complete-codec boundary and reciprocal CCSDS edge. */
class Ccsds121UInt16CodecNativeContractsSpec extends AnyFlatSpec {
  behavior of "native complete CCSDS-121 UInt16 codec contracts"

  private def port(contract: ModuleContract, name: String): PortContract =
    contract.ports.find(_.name == name).getOrElse(fail(s"missing port $name"))

  it should "publish reciprocal exact profile contracts" in {
    val compressor = Ccsds121UInt16CodecContracts.compressor
    val decompressor = Ccsds121UInt16CodecContracts.decompressor
    assert(compressor.schema == ContractSchema.moduleContract17)
    assert(decompressor.schema == ContractSchema.moduleContract17)
    assert(compressor.correctness == CorrectnessClass.Exact)
    assert(decompressor.correctness == CorrectnessClass.Exact)
    assert(compressor.inverse.contains(decompressor.identity))
    assert(decompressor.inverse.contains(compressor.identity))
    assert(compressor.reuseScope == ReuseScope.PipelineRecipe("ccsds121"))
    assert(decompressor.reuseScope == ReuseScope.PipelineRecipe("ccsds121"))
    assert(CategoryContractPolicy.validate(compressor).isEmpty)
    assert(CategoryContractPolicy.validate(decompressor).isEmpty)
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(compressor), RegistryEntry(decompressor))).isRight)
  }

  it should "freeze UInt16, J64, RSI1, and physical stream payloads" in {
    val compressor = Ccsds121UInt16CodecContracts.compressor
    val decompressor = Ccsds121UInt16CodecContracts.decompressor
    val parameters = compressor.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap
    assert(parameters("format") == ScalarFormat.UInt(16).canonicalName)
    assert(parameters("block-samples") == "64")
    assert(parameters("reference-interval-blocks") == "1")
    assert(parameters("enabled-basic-options") ==
      "split-k0-through-k13-and-raw")
    assert(port(compressor, "in").payload ==
      port(decompressor, "out").payload)
    assert(port(compressor, "out").payload ==
      port(decompressor, "in").payload)
    assert(compressor.inputs.map(_.name) == Vector("cfg", "in"))
    assert(compressor.outputs.map(_.name) ==
      Vector("out", "info", "error", "busy"))
  }

  it should "declare a direct native encoded-byte edge" in {
    val graph = Ccsds121UInt16CodecContracts.roundTrip.fold(
      issues => fail(issues.mkString(", ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.edges.head.outputName == "out")
    assert(graph.edges.head.inputName == "in")
  }
}
