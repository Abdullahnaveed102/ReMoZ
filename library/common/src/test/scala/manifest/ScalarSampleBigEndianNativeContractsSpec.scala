/*
 * ReMoZ | manifest | ScalarSampleBigEndianNativeContractsSpec
 *
 * - Publish reciprocal generic contracts at every supported width.
 * - Keep byte grouping incompatible across stored widths.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Native-contract checks for reciprocal big-endian scalar transport. */
class ScalarSampleBigEndianNativeContractsSpec extends AnyFlatSpec {
  behavior of "native big-endian scalar transport contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail("missing " + name))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail("missing " + name))

  it should "publish reciprocal generic contracts at every supported width" in {
    Vector(8, 16, 32, 64).foreach { width =>
      val serializer = ScalarSampleBigEndianContracts.serializer(width)
      val parser = ScalarSampleBigEndianContracts.parser(width)
      assert(serializer.category == ModuleCategory.InterfaceAdapter)
      assert(parser.category == ModuleCategory.InterfaceAdapter)
      assert(serializer.reuseScope == ReuseScope.GenericPrimitive)
      assert(parser.reuseScope == ReuseScope.GenericPrimitive)
      assert(serializer.correctness == CorrectnessClass.Exact)
      assert(parser.correctness == CorrectnessClass.Exact)
      assert(serializer.inverse.contains(
        ScalarSampleBigEndianContracts.parserIdentity))
      assert(parser.inverse.contains(
        ScalarSampleBigEndianContracts.serializerIdentity))
      assert(output(serializer, "out").payload ==
        input(parser, "in").payload)
      assert(CategoryContractPolicy.validate(serializer).isEmpty,
        CategoryContractPolicy.validate(serializer).mkString("; "))
      assert(CategoryContractPolicy.validate(parser).isEmpty,
        CategoryContractPolicy.validate(parser).mkString("; "))
    }
  }

  it should "keep byte grouping incompatible across stored widths" in {
    assert(ScalarSampleBigEndianContracts.bytePayload(32) !=
      ScalarSampleBigEndianContracts.bytePayload(64))
  }

  it should "build a fully native direct reciprocal graph" in {
    val graph = ScalarSampleBigEndianInstanceGraphs.roundTrip(32)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
    assert(graph.edges.head.outputName == "out")
    assert(graph.edges.head.inputName == "in")
  }

  it should "reject every unsupported public width" in {
    Vector(0, 7, 24, 128).foreach { width =>
      assertThrows[IllegalArgumentException] {
        ScalarSampleBigEndianContracts.serializer(width)
      }
      assertThrows[IllegalArgumentException] {
        ScalarSampleBigEndianContracts.parser(width)
      }
      assertThrows[IllegalArgumentException] {
        ScalarSampleBigEndianInstanceGraphs.roundTrip(width)
      }
    }
  }
}
