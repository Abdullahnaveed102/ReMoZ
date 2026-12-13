/*
 * ReMoZ | manifest | MsbFixedFieldNativeContractsSpec
 *
 * - Publish strict reciprocal generic contracts for SZx map widths.
 * - Make one-bit and two-bit byte formats incompatible.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Publication-contract and direct-edge checks for fixed-width MSB fields. */
class MsbFixedFieldNativeContractsSpec extends AnyFlatSpec {
  behavior of "native MSB fixed-field contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail("missing " + name))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail("missing " + name))

  it should "publish strict reciprocal generic contracts for SZx map widths" in {
    Vector((1, 32), (2, 128)).foreach {
      case (width, capacity) =>
        val packer = MsbFixedFieldContracts.packer(width, capacity)
        val parser = MsbFixedFieldContracts.parser(width, capacity)
        assert(packer.category == ModuleCategory.BitstreamEntropy)
        assert(parser.category == ModuleCategory.BitstreamEntropy)
        assert(packer.reuseScope == ReuseScope.GenericPrimitive)
        assert(parser.reuseScope == ReuseScope.GenericPrimitive)
        assert(packer.correctness == CorrectnessClass.Exact)
        assert(parser.correctness == CorrectnessClass.Exact)
        assert(packer.inverse.contains(MsbFixedFieldContracts.parserIdentity))
        assert(parser.inverse.contains(MsbFixedFieldContracts.packerIdentity))
        assert(output(packer, "out").payload == input(parser, "in").payload)
        assert(CategoryContractPolicy.validate(packer).isEmpty,
          CategoryContractPolicy.validate(packer).mkString("; "))
        assert(CategoryContractPolicy.validate(parser).isEmpty,
          CategoryContractPolicy.validate(parser).mkString("; "))
    }
  }

  it should "make one-bit and two-bit byte formats incompatible" in {
    assert(MsbFixedFieldContracts.bytes(1) !=
      MsbFixedFieldContracts.bytes(2))
    assert(MsbFixedFieldContracts.field(1) !=
      MsbFixedFieldContracts.field(2))
  }

  it should "build fully native direct graphs for both SZx uses" in {
    Vector((1, 32), (2, 128)).foreach {
      case (width, capacity) =>
        val graph = MsbFixedFieldInstanceGraphs
          .roundTrip(width, capacity)
          .fold(issues => fail(issues.mkString("; ")), identity)
        assert(graph.nodeCount == 2)
        assert(graph.edgeCount == 1)
        assert(graph.isFullyNative)
        assert(graph.edges.head.outputName == "out")
        assert(graph.edges.head.inputName == "in")
    }
  }

  it should "reject unsupported public configurations" in {
    assertThrows[IllegalArgumentException] {
      MsbFixedFieldContracts.packer(3, 32)
    }
    assertThrows[IllegalArgumentException] {
      MsbFixedFieldContracts.parser(1, 0)
    }
    assertThrows[IllegalArgumentException] {
      MsbFixedFieldContracts.config(4097)
    }
    assertThrows[IllegalArgumentException] {
      MsbFixedFieldInstanceGraphs.roundTrip(8, 0)
    }
  }
}
