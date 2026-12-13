/*
 * ReMoZ | manifest | BoundedStoredWordCutContractsSpec
 *
 * - Publish reciprocal generic exact adapter contracts.
 * - Lock self-describing word and split-parts records.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.{
  AlpRdStoredWordCutParameters,
  BoundedStoredWordCutParameters
}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class BoundedStoredWordCutContractsSpec extends AnyFlatSpec {
  behavior of "BoundedStoredWordCut native contracts"

  private val parameters = AlpRdStoredWordCutParameters.binary32
  private val format = ScalarFormat.binary32

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input"))
  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output"))

  it should "publish reciprocal generic exact adapter contracts" in {
    val splitter = BoundedStoredWordCutContracts.splitter(format, parameters)
    val joiner = BoundedStoredWordCutContracts.joiner(format, parameters)

    assert(splitter.inverse.contains(
      BoundedStoredWordCutContracts.joinerIdentity))
    assert(joiner.inverse.contains(
      BoundedStoredWordCutContracts.splitterIdentity))
    Vector(splitter, joiner).foreach { contract =>
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
      assert(contract.stateScope == StateScope.Beat)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.numericOperationPolicy.isEmpty)
      assert(contract.maxOutputPerInput.contains(1))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
      assert(contract.elaborationParameters.map(binding =>
        binding.name -> binding.value).toMap == Map(
        "source-format" -> "ieee-binary32",
        "word-width" -> "32",
        "minimum-right-width" -> "16",
        "maximum-right-width" -> "31"
      ))
    }
    assert(TypeCompatibility.ports(
      output(splitter), input(joiner)) == TypeCompatibility.Direct)
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(splitter), RegistryEntry(joiner))).isRight)
  }

  it should "lock self-describing word and split-parts records" in {
    val splitter = BoundedStoredWordCutContracts.splitter(format, parameters)
    val word = input(splitter).payload.asInstanceOf[PayloadType.NumericRecord]
    val parts = output(splitter).payload.asInstanceOf[PayloadType.NumericRecord]

    assert(word.fields.map(field =>
      field.name -> field.format.storageBits) == Vector(
      "stored_bits" -> 32,
      "right_width" -> 6,
      "is_valid" -> 1
    ))
    assert(parts.fields.map(field =>
      field.name -> field.format.storageBits) == Vector(
      "left_bits" -> 16,
      "right_bits" -> 31,
      "right_width" -> 6,
      "is_valid" -> 1
    ))
    assert(input(BoundedStoredWordCutContracts.joiner(
      format, parameters)).payload == parts)
  }

  it should "build the direct two-node ALP-RD round-trip graph" in {
    val graph = BoundedStoredWordCutInstanceGraphs
      .roundTrip(format, parameters)
      .fold(
        issues => fail(issues.map(_.message).mkString("; ")),
        identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
    assert(graph.edges.head.outputName == "out")
    assert(graph.edges.head.inputName == "in")
  }

  it should "reject a source representation with the wrong storage width" in {
    intercept[IllegalArgumentException] {
      BoundedStoredWordCutContracts.splitter(
        ScalarFormat.binary16, parameters)
    }
    intercept[IllegalArgumentException] {
      BoundedStoredWordCutContracts.joiner(
        ScalarFormat.UInt(64), parameters)
    }
    intercept[IllegalArgumentException] {
      BoundedStoredWordCutContracts.splitter(
        null.asInstanceOf[ScalarFormat], parameters)
    }
  }

  it should "distinguish incompatible cut ranges at the type boundary" in {
    val other = BoundedStoredWordCutParameters(32, 20, 31)
    val producer =
      BoundedStoredWordCutContracts.splitter(format, parameters)
    val consumer =
      BoundedStoredWordCutContracts.joiner(format, other)
    val compatibility =
      TypeCompatibility.ports(output(producer), input(consumer))
    assert(!compatibility.directlyConnectable)
    assert(compatibility.isInstanceOf[TypeCompatibility.Incompatible])
  }
}
