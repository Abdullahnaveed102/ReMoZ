/*
 * ReMoZ | manifest | CompactHuffmanTreeByteNativeContractsSpec
 *
 * - Publish a reciprocal 256-entry UInt16 format for HPEZ.
 * - Reject capacity and symbol-width substitutions.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the compact tree format to one reciprocal, capacity-aware type. */
class CompactHuffmanTreeByteNativeContractsSpec extends AnyFlatSpec {
  behavior of "compact preorder Huffman-tree native contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name"))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name"))

  it should "publish a reciprocal 256-entry UInt16 format for HPEZ" in {
    val serializer = CompactHuffmanTreeByteContracts.serializer(
      symbolBits = 16, sampleBits = 16, maxCodeEntries = 256)
    val parser = CompactHuffmanTreeByteContracts.parser(
      symbolBits = 16,
      sampleBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 16,
      frameIdBits = 16)
    val decoder = MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
      symbolBits = 16,
      maxFrameSymbols = 256,
      maxNodes = 511,
      maxBytes = 512,
      frameIdBits = 16)

    assert(serializer.inverse.contains(parser.identity))
    assert(parser.inverse.contains(serializer.identity))
    assert(serializer.category == ModuleCategory.FormatEncapsulation)
    assert(parser.category == ModuleCategory.ProtocolController)
    assert(parser.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(serializer.reuseScope == ReuseScope.GenericPrimitive)
    assert(parser.reuseScope == ReuseScope.GenericPrimitive)
    assert(serializer.correctness == CorrectnessClass.Structural)
    assert(parser.correctness == CorrectnessClass.Structural)
    assert(output(serializer, "out").payload == input(parser, "in").payload)
    assert(output(parser, "node").payload == input(decoder, "node").payload)

    val treeBytes = output(serializer, "out").payload
      .asInstanceOf[PayloadType.Bytes]
    assert(treeBytes.bytesPerBeat == 1)
    assert(treeBytes.formatIdentity.contains(
      "modularhwcomp.format.compact-huffman-preorder-v1-s16-p16-e256"))

    Vector(serializer, parser, decoder).foreach { contract =>
      assert(CategoryContractPolicy.validate(contract).isEmpty)
    }
    assert(ModuleRegistry.build(Vector(
      RegistryEntry(serializer), RegistryEntry(parser))).isRight)
  }

  it should "reject capacity and symbol-width substitutions" in {
    val base = CompactHuffmanTreeByteContracts.byteFrame(16, 16, 256)
    val fewerEntries =
      CompactHuffmanTreeByteContracts.byteFrame(16, 16, 128)
    val widerStorage =
      CompactHuffmanTreeByteContracts.byteFrame(16, 32, 256)
    assert(TypeCompatibility.payload(base, base) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(base, fewerEntries)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(base, widerStorage)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assertThrows[IllegalArgumentException] {
      CompactHuffmanTreeByteContracts.serializer(16, 16, 257)
    }
  }
}
