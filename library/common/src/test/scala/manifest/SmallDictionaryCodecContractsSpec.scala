/*
 * ReMoZ | manifest | SmallDictionaryCodecContractsSpec
 *
 * - Publish an exact generic reciprocal pair.
 * - Lock the full dictionary and explicit exception record.
 */

package modularhwcomp.manifest

import modularhwcomp.coding.{
  AlpRdSmallDictionaryParameters,
  SmallDictionaryCodecParameters
}
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class SmallDictionaryCodecContractsSpec extends AnyFlatSpec {
  behavior of "SmallDictionaryCodec native contracts"

  private val parameters = AlpRdSmallDictionaryParameters.binary32
  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input"))
  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output"))

  it should "publish an exact generic reciprocal pair" in {
    val encoder = SmallDictionaryCodecContracts.encoder(parameters)
    val decoder = SmallDictionaryCodecContracts.decoder(parameters)
    Vector(encoder, decoder).foreach { contract =>
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
      assert(contract.stateScope == StateScope.Beat)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.numericOperationPolicy.isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
      assert(contract.elaborationParameters.map(binding =>
        binding.name -> binding.value).toMap == Map(
        "key-width" -> "16",
        "maximum-entries" -> "8"
      ))
    }
    assert(encoder.inverse.contains(
      SmallDictionaryCodecContracts.decoderIdentity))
    assert(decoder.inverse.contains(
      SmallDictionaryCodecContracts.encoderIdentity))
    assert(TypeCompatibility.ports(
      output(encoder), input(decoder)) == TypeCompatibility.Direct)
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(encoder), RegistryEntry(decoder))).isRight)
  }

  it should "lock the full dictionary and explicit exception record" in {
    val encoder = SmallDictionaryCodecContracts.encoder(parameters)
    val request =
      input(encoder).payload.asInstanceOf[PayloadType.NumericRecord]
    val encoded =
      output(encoder).payload.asInstanceOf[PayloadType.NumericRecord]

    assert(request.fields.head.name == "key")
    assert(request.fields.count(_.name.startsWith("dictionary_")) == 8)
    assert(request.fields.takeRight(2).map(_.name) ==
      Vector("entry_count", "is_valid"))
    assert(encoded.fields.take(3).map(_.name) == Vector(
      "dictionary_index", "is_exception", "exception_key"))
    assert(encoded.fields.count(_.name.startsWith("dictionary_")) == 9)
    assert(encoded.fields.find(_.name == "dictionary_index")
      .exists(_.format.storageBits == 3))
    assert(encoded.fields.find(_.name == "entry_count")
      .exists(_.format.storageBits == 4))
  }

  it should "build one direct two-node round-trip graph" in {
    val graph = SmallDictionaryCodecInstanceGraphs
      .roundTrip(parameters)
      .fold(
        issues => fail(issues.map(_.message).mkString("; ")),
        identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }

  it should "reject invalid elaboration shapes" in {
    intercept[IllegalArgumentException] {
      SmallDictionaryCodecParameters(0, 8)
    }
    intercept[IllegalArgumentException] {
      SmallDictionaryCodecParameters(16, 1)
    }
  }

  it should "make differently shaped dictionaries nonconnectable" in {
    val producer =
      SmallDictionaryCodecContracts.encoder(parameters)
    val consumer = SmallDictionaryCodecContracts.decoder(
      SmallDictionaryCodecParameters(12, 8))
    val compatibility =
      TypeCompatibility.ports(output(producer), input(consumer))
    assert(!compatibility.directlyConnectable)
    assert(compatibility.isInstanceOf[TypeCompatibility.Incompatible])
  }
}
