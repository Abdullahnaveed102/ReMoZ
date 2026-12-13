/*
 * ReMoZ | manifest | CcsdsBasicSequenceNativeContractsSpec
 *
 * - Match the selected 4,096-sample physical metadata widths.
 * - Publish reciprocal exact format-encapsulation contracts.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  CcsdsBasicSequenceFormatConfig,
  CcsdsBasicSequenceInfo,
  CcsdsBasicSequenceParseConfig
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks sequence records, terminal padding, reuse scope, and native edges. */
class CcsdsBasicSequenceNativeContractsSpec extends AnyFlatSpec {
  behavior of "CCSDS Basic sequence native contracts"

  private def port(
      contract: ModuleContract,
      direction: PortDirection,
      name: String): PortContract = contract.ports.find(item =>
    item.direction == direction && item.name == name).getOrElse(
    fail(s"${contract.identity} has no $direction port $name"))

  private def graph(
      value: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = value.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity)

  it should "match the selected 4,096-sample physical metadata widths" in {
    val formatCfg = new CcsdsBasicSequenceFormatConfig(64)
    val parseCfg = new CcsdsBasicSequenceParseConfig(64, 65792)
    val info = new CcsdsBasicSequenceInfo(64, 65792)

    assert(formatCfg.elements.keySet == Set("frameId", "blockCount"))
    assert(formatCfg.frameId.getWidth == 16)
    assert(formatCfg.blockCount.getWidth == 7)
    assert(parseCfg.elements.keySet == Set("frameId", "blockCount", "byteCount"))
    assert(parseCfg.byteCount.getWidth == 14)
    assert(info.elements.keySet ==
      Set("frameId", "blockCount", "bitCount", "byteCount"))
    assert(info.byteCount.getWidth == 14)
  }

  it should "publish reciprocal exact format-encapsulation contracts" in {
    val format = ScalarFormat.UInt(16)
    val packer = CcsdsBasicSequenceContracts.packer(format)
    val parser = CcsdsBasicSequenceContracts.parser(format)

    Vector(packer, parser).foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.FormatEncapsulation)
      assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope ==
        ReuseScope.FormatBoundary("ccsds121-basic-sequence"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}")
    }
    assert(packer.inverse.contains(parser.identity))
    assert(parser.inverse.contains(packer.identity))
    assert(ModuleRegistry.build(Vector(
      RegistryEntry(packer), RegistryEntry(parser))).isRight)
  }

  it should "connect existing block and generic byte schemas directly" in {
    val format = ScalarFormat.UInt(16)
    val packer = CcsdsBasicSequenceContracts.packer(format)
    val parser = CcsdsBasicSequenceContracts.parser(format)
    val formatter = CcsdsBasicBlockContracts.formatter(format)
    val blockParser = CcsdsBasicBlockContracts.parser(format)

    assert(TypeCompatibility.ports(
      port(formatter, PortDirection.Output, "out"),
      port(packer, PortDirection.Input, "in")) == TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(packer, PortDirection.Output, "out"),
      port(parser, PortDirection.Input, "in")) == TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(parser, PortDirection.Output, "parse_cfg"),
      port(blockParser, PortDirection.Input, "cfg")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(parser, PortDirection.Output, "out"),
      port(blockParser, PortDirection.Input, "in")) ==
      TypeCompatibility.Direct)
    assert(port(packer, PortDirection.Input, "block").payload ==
      port(parser, PortDirection.Input, "block").payload)
  }

  it should "build the truthful reciprocal byte edge only" in {
    val value = graph(CcsdsBasicSequenceContracts.roundTrip(
      ScalarFormat.UInt(16)))
    assert(value.nodeCount == 2)
    assert(value.edgeCount == 1)
    assert(value.nativeNodeCount == 2)
    assert(value.isFullyNative)
    assert(value.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") ==
      Vector("packer.out->parser.in"))
  }

  it should "reject signed, floating, null, and invalid sequence capacities" in {
    assertThrows[IllegalArgumentException](
      CcsdsBasicSequenceContracts.packer(ScalarFormat.SInt(16)))
    assertThrows[IllegalArgumentException](
      CcsdsBasicSequenceContracts.parser(ScalarFormat.binary32))
    assertThrows[IllegalArgumentException](
      CcsdsBasicSequenceContracts.packer(null))
    assertThrows[IllegalArgumentException](
      CcsdsBasicSequenceContracts.packer(
        ScalarFormat.UInt(16), maxBlocks = 0))
    assertThrows[IllegalArgumentException](
      CcsdsBasicSequenceContracts.parser(
        ScalarFormat.UInt(16), maxBits = 0))
    assertThrows[IllegalArgumentException](
      CcsdsBasicSequenceContracts.parser(
        ScalarFormat.UInt(16), frameIdBits = 8))
  }
}
