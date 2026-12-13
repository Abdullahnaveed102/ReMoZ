/*
 * ReMoZ | manifest | CcsdsRiceSplitJoinNativeContractsSpec
 *
 * - Publish reciprocal generic contracts over residual-only frames.
 * - Match the existing quotient, remainder, and config schemas.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks residual-only semantics, reciprocal ports, and direct native edges. */
class CcsdsRiceSplitJoinNativeContractsSpec extends AnyFlatSpec {
  behavior of "CCSDS Rice mapped-value split/join contracts"

  private def port(
      contract: ModuleContract,
      direction: PortDirection,
      name: String
  ): PortContract = contract.ports.find(item =>
    item.direction == direction && item.name == name).getOrElse(
    fail(s"${contract.identity} has no $direction port $name"))

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(item =>
      s"${item.code}: ${item.message}").mkString("; ")),
    identity)

  it should "publish reciprocal generic contracts over residual-only frames" in {
    val format = ScalarFormat.UInt(16)
    val splitter = CcsdsRiceSplitJoinContracts.splitter(format)
    val joiner = CcsdsRiceSplitJoinContracts.joiner(format)

    Vector(splitter, joiner).foreach { contract =>
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}")
    }
    assert(splitter.inverse.contains(joiner.identity))
    assert(joiner.inverse.contains(splitter.identity))
    assert(splitter.maxOutputPerInput.contains(2))
    assert(joiner.maxOutputPerInput.contains(1))
    assert(ModuleRegistry.build(
      Vector(RegistryEntry(splitter), RegistryEntry(joiner))).isRight)

    val mapped = port(splitter, PortDirection.Input, "in").payload
    assert(mapped == CcsdsRiceSplitJoinContracts.mappedFrame(format))
    assert(mapped != CcsdsPreprocessorContracts.mappedPayload(format))
    val bindings = mapped.asInstanceOf[PayloadType.FramedNumericRecord]
      .parameters.map(item => item.name -> item.value).toMap
    assert(bindings("frame-domain") == "residuals-only-no-reference")
  }

  it should "match the existing quotient, remainder, and config schemas" in {
    val format = ScalarFormat.UInt(16)
    val splitter = CcsdsRiceSplitJoinContracts.splitter(format)
    val joiner = CcsdsRiceSplitJoinContracts.joiner(format)

    assert(port(splitter, PortDirection.Input, "cfg").payload ==
      CcsdsRiceFieldContracts.fieldConfig(format, 63, 13))
    assert(port(splitter, PortDirection.Output, "quotient").payload ==
      CcsdsRiceFieldContracts.quotientFrame(format, 63, 13))
    assert(port(splitter, PortDirection.Output, "remainder").payload ==
      CcsdsRiceFieldContracts.remainderFrame(format, 63, 13))
    assert(TypeCompatibility.ports(
      port(splitter, PortDirection.Output, "quotient"),
      port(joiner, PortDirection.Input, "quotient")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(splitter, PortDirection.Output, "remainder"),
      port(joiner, PortDirection.Input, "remainder")) ==
      TypeCompatibility.Direct)
  }

  it should "build one truthful two-edge native reciprocal graph" in {
    val graph = requireGraph(
      CcsdsRiceSplitJoinContracts.roundTrip(ScalarFormat.UInt(16)))
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 2)
    assert(graph.nativeNodeCount == 2)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") ==
      Vector(
        "splitter.quotient->joiner.quotient",
        "splitter.remainder->joiner.remainder"))
  }

  it should "reject signed, floating, null, and invalid domains" in {
    assertThrows[IllegalArgumentException](
      CcsdsRiceSplitJoinContracts.splitter(ScalarFormat.SInt(16)))
    assertThrows[IllegalArgumentException](
      CcsdsRiceSplitJoinContracts.joiner(ScalarFormat.binary32))
    assertThrows[IllegalArgumentException](
      CcsdsRiceSplitJoinContracts.splitter(null))
    assertThrows[IllegalArgumentException](
      CcsdsRiceSplitJoinContracts.splitter(
        ScalarFormat.UInt(16), maxCodes = 0))
    assertThrows[IllegalArgumentException](
      CcsdsRiceSplitJoinContracts.joiner(
        ScalarFormat.UInt(16), maxK = 16))
  }
}
