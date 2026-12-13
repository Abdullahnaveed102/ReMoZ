/*
 * ReMoZ | manifest | CcsdsBasicBlockNativeContractsSpec
 *
 * - Match the selected UInt16 physical record widths.
 * - Publish reciprocal format-specific contracts.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  CcsdsBasicBlockFormatConfig,
  CcsdsBasicBlockHeader,
  CcsdsBasicBlockInfo,
  CcsdsBasicBlockParseConfig
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks physical records, exact grammar, reuse scope, and native data edges. */
class CcsdsBasicBlockNativeContractsSpec extends AnyFlatSpec {
  behavior of "CCSDS Basic block native contracts"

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

  it should "match the selected UInt16 physical record widths" in {
    val cfg = new CcsdsBasicBlockFormatConfig(16, 63, 13)
    val parseCfg = new CcsdsBasicBlockParseConfig(63)
    val header = new CcsdsBasicBlockHeader(16, 63, 13)
    val info = new CcsdsBasicBlockInfo(16, 63, 13)
    assert(cfg.elements.keySet ==
      Set("frameId", "codeCount", "raw", "k", "reference"))
    assert(cfg.frameId.getWidth == 16)
    assert(cfg.codeCount.getWidth == 6)
    assert(cfg.k.getWidth == 4)
    assert(cfg.reference.getWidth == 16)
    assert(parseCfg.elements.keySet == Set("frameId", "codeCount"))
    assert(header.elements.keySet ==
      Set("frameId", "codeCount", "raw", "k", "reference"))
    assert(info.elements.keySet ==
      Set("frameId", "codeCount", "raw", "k", "validBits"))
    assert(info.validBits.getWidth == 22)
  }

  it should "publish reciprocal format-specific contracts" in {
    val format = ScalarFormat.UInt(16)
    val formatter = CcsdsBasicBlockContracts.formatter(format)
    val parser = CcsdsBasicBlockContracts.parser(format)

    Vector(formatter, parser).foreach { contract =>
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope ==
        ReuseScope.FormatBoundary("ccsds121-basic"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}")
    }
    assert(formatter.inverse.contains(parser.identity))
    assert(parser.inverse.contains(formatter.identity))
    assert(ModuleRegistry.build(
      Vector(RegistryEntry(formatter), RegistryEntry(parser))).isRight)

    val bitBindings = port(formatter, PortDirection.Output, "out").payload
      .asInstanceOf[PayloadType.Record].parameters
      .map(item => item.name -> item.value).toMap
    assert(bitBindings("bit-order") == "msb-first")
    assert(bitBindings("max-bits") == "4129607")
    assert(bitBindings("final-padding-owner") ==
      "enclosing-sequence-byte-packer")
  }

  it should "connect every payload phase to its existing native schema" in {
    val format = ScalarFormat.UInt(16)
    val formatter = CcsdsBasicBlockContracts.formatter(format)
    val parser = CcsdsBasicBlockContracts.parser(format)

    assert(port(formatter, PortDirection.Input, "raw").payload ==
      CcsdsRiceSplitJoinContracts.mappedFrame(format))
    assert(port(formatter, PortDirection.Input, "unary").payload ==
      CcsdsRiceFieldContracts.unaryBitFrame(format, 63, 13))
    assert(port(formatter, PortDirection.Input, "remainder").payload ==
      CcsdsRiceFieldContracts.remainderBitFrame(format, 63, 13))
    assert(TypeCompatibility.ports(
      port(formatter, PortDirection.Output, "out"),
      port(parser, PortDirection.Input, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(parser, PortDirection.Output, "raw"),
      port(formatter, PortDirection.Input, "raw")) ==
      TypeCompatibility.Direct)
  }

  it should "build only the truthful direct block-bit edge" in {
    val graph = requireGraph(
      CcsdsBasicBlockContracts.roundTrip(ScalarFormat.UInt(16)))
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") ==
      Vector("formatter.out->parser.in"))
  }

  it should "reject unsupported numeric and elaboration profiles" in {
    assertThrows[IllegalArgumentException](
      CcsdsBasicBlockContracts.formatter(ScalarFormat.SInt(16)))
    assertThrows[IllegalArgumentException](
      CcsdsBasicBlockContracts.parser(ScalarFormat.binary32))
    assertThrows[IllegalArgumentException](
      CcsdsBasicBlockContracts.formatter(null))
    assertThrows[IllegalArgumentException](
      CcsdsBasicBlockContracts.formatter(
        ScalarFormat.UInt(16), maxCodes = 0))
    assertThrows[IllegalArgumentException](
      CcsdsBasicBlockContracts.parser(
        ScalarFormat.UInt(16), maxK = 14))
  }
}
