/*
 * ReMoZ | manifest | PositionFlagBitmapNativeContractsSpec
 *
 * - Declare exact reciprocal schema-1.7 frame transforms.
 * - Make the packed byte edge direct and keep count authoritative.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the generic position-bitmap pair to its native schema-1.7 boundary. */
class PositionFlagBitmapNativeContractsSpec extends AnyFlatSpec {
  behavior of "native position-flag bitmap contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(contract.identity.toString + " has no input " + name))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(contract.identity.toString + " has no output " + name))

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(item => item.name -> item.value).toMap

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(item =>
      item.code + ": " + item.message).mkString("; ")),
    identity
  )

  it should "declare exact reciprocal schema-1.7 frame transforms" in {
    val packer = PositionFlagBitmapContracts.packer(64)
    val parser = PositionFlagBitmapContracts.parser(64)

    assert(packer.identity.value ==
      "modularhwcomp.generic.coding.position-flag-bitmap-packer")
    assert(parser.identity.value ==
      "modularhwcomp.generic.coding.position-flag-bitmap-parser")
    assert(packer.schema == ContractSchema.moduleContract17)
    assert(parser.schema == ContractSchema.moduleContract17)
    assert(packer.contractRevision == SchemaRevision(1, 0))
    assert(parser.contractRevision == SchemaRevision(1, 0))
    assert(packer.inverse.contains(parser.identity))
    assert(parser.inverse.contains(packer.identity))

    Seq(packer, parser).foreach { contract =>
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
      assert(contract.numericOperationPolicy.isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        contract.identity.toString + ": " +
          CategoryContractPolicy.validate(contract).mkString(", "))
    }
    assert(packer.maxOutputPerInput.contains(1))
    assert(parser.maxOutputPerInput.contains(8))
  }

  it should "make the packed byte edge direct and keep count authoritative" in {
    val packer = PositionFlagBitmapContracts.packer(64)
    val parser = PositionFlagBitmapContracts.parser(64)
    val expectedParameters = Map(
      "bitmap-bit-order" -> "lsb-position-first",
      "max-positions" -> "64",
      "terminal-padding" -> "zero-high-bits"
    )

    assert(parameters(packer) == expectedParameters)
    assert(parameters(parser) == expectedParameters)
    assert(input(packer, "cfg").payload == input(parser, "cfg").payload)
    assert(input(packer, "cfg").payload.toString.contains("count-bits"))
    assert(input(packer, "in").payload == output(parser, "out").payload)
    assert(output(packer, "out").payload == input(parser, "in").payload)
    assert(TypeCompatibility.ports(
      output(packer, "out"), input(parser, "in")) ==
      TypeCompatibility.Direct)

    val packedDescription = output(packer, "out").description.toLowerCase
    val parsedInputDescription = input(parser, "in").description.toLowerCase
    assert(packedDescription.contains("lsb"))
    assert(packedDescription.contains("high bits"))
    assert(parsedInputDescription.contains("zero high"))
    assert(input(packer, "in").description.contains("caller-defined"))
  }

  it should "register only the complete reciprocal pair" in {
    val packer = PositionFlagBitmapContracts.packer(64)
    val parser = PositionFlagBitmapContracts.parser(64)
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(packer), RegistryEntry(parser))).isRight)

    val missing = ModuleRegistry.build(Seq(RegistryEntry(packer)))
    assert(missing.isLeft)
    assert(missing.left.toOption.get.exists(_.code == "missing-inverse"))

    val broken = ModuleRegistry.build(Seq(
      RegistryEntry(packer), RegistryEntry(parser.copy(inverse = None))))
    assert(broken.isLeft)
    assert(broken.left.toOption.get.exists(_.code == "nonreciprocal-inverse"))
  }

  it should "build the native byte round trip without fabricating config edges" in {
    val graph = requireGraph(PositionFlagBitmapInstanceGraphs.roundTrip(64))
    assert(graph.identity ==
      PositionFlagBitmapInstanceGraphs.roundTripIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName
    ) == Vector("packer.out->parser.in"))
  }

  it should "reject capacities outside the RTL domain" in {
    Seq(0, 4097).foreach { capacity =>
      assertThrows[IllegalArgumentException](
        PositionFlagBitmapContracts.packer(capacity))
      assertThrows[IllegalArgumentException](
        PositionFlagBitmapContracts.parser(capacity))
      assertThrows[IllegalArgumentException](
        PositionFlagBitmapInstanceGraphs.roundTrip(capacity))
    }
    assert(PositionFlagBitmapContracts.packer(1).ports.nonEmpty)
    assert(PositionFlagBitmapContracts.parser(4096).ports.nonEmpty)
  }
}
