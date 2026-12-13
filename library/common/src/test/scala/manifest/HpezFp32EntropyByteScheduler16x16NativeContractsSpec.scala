/*
 * ReMoZ | manifest | HpezFp32EntropyByteScheduler16x16NativeContractsSpec
 *
 * - Publish exact project-tree and generic entropy-byte boundaries.
 * - Publish the exact reciprocal decoder boundary.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks HPEZ's compact byte stage to reusable tree and entropy adapters. */
class HpezFp32EntropyByteScheduler16x16NativeContractsSpec
    extends AnyFlatSpec {
  behavior of "HPEZ Q2 compact entropy byte native contract"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name"))

  it should "publish exact project-tree and generic entropy-byte boundaries" in {
    val service = HpezFp32EntropyByteScheduler16x16Contracts.service
    val core = HpezFp32EntropyArtifactScheduler16x16Contracts.service
    val treeSerializer = CompactHuffmanTreeByteContracts.serializer(
      symbolBits = 16, sampleBits = 16, maxCodeEntries = 256)
    val packer =
      MsbHuffmanContracts.msbEntropyBitToByte(4096, frameIdBits = 16)

    assert(service.category == ModuleCategory.FormatEncapsulation)
    assert(service.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(service.reuseScope == ReuseScope.FamilyCore("hpez"))
    assert(service.correctness == CorrectnessClass.Exact)
    assert(service.inverse.contains(
      HpezFp32EntropyByteScheduler16x16Contracts.decoderIdentity))
    assert(CategoryContractPolicy.validate(service).isEmpty)
    assert(input(service, "descriptor").payload ==
      input(core, "descriptor").payload)
    assert(input(service, "dense_in").payload ==
      input(core, "dense_in").payload)
    assert(output(service, "tree_bytes").payload ==
      output(treeSerializer, "out").payload)
    assert(output(service, "entropy_bytes").payload ==
      output(packer, "out").payload)
    assert(output(service, "tree_bytes").payload
      .asInstanceOf[PayloadType.Bytes].formatIdentity.contains(
        "modularhwcomp.format.compact-huffman-preorder-v1-s16-p16-e256"))
    assert(output(service, "complete").description.contains("final entropy byte"))
    assert(service.elaborationParameters.exists(binding =>
      binding.name == "format-compatibility" &&
        binding.value ==
          "algorithm-and-reconstruction-matched-project-stream"))
  }

  it should "publish the exact reciprocal decoder boundary" in {
    val forward = HpezFp32EntropyByteScheduler16x16Contracts.service
    val decoder = HpezFp32EntropyByteScheduler16x16Contracts.decoder
    assert(decoder.inverse.contains(forward.identity))
    assert(decoder.category == ModuleCategory.FormatEncapsulation)
    assert(decoder.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(decoder.reuseScope == ReuseScope.FamilyCore("hpez"))
    assert(decoder.correctness == CorrectnessClass.Exact)
    assert(CategoryContractPolicy.validate(decoder).isEmpty)
    assert(input(decoder, "tree_bytes").payload ==
      output(forward, "tree_bytes").payload)
    assert(input(decoder, "entropy_bytes").payload ==
      output(forward, "entropy_bytes").payload)
    assert(output(decoder, "out").payload ==
      MsbHuffmanContracts.entropySymbolFrame(16, 256))
  }

  it should "build a fully native direct data graph" in {
    val graph =
      HpezFp32EntropyByteScheduler16x16InstanceGraphs.implementation
    assert(graph.isRight, graph.left.toOption.getOrElse(Vector.empty))
    val built = graph.toOption.get
    assert(built.nodeCount == 3)
    assert(built.edgeCount == 2)
    assert(built.isFullyNative)

    val inverse =
      HpezFp32EntropyByteScheduler16x16InstanceGraphs.inverse
    assert(inverse.isRight, inverse.left.toOption.getOrElse(Vector.empty))
    val inverseBuilt = inverse.toOption.get
    assert(inverseBuilt.nodeCount == 2)
    assert(inverseBuilt.edgeCount == 1)
    assert(inverseBuilt.isFullyNative)
  }
}
