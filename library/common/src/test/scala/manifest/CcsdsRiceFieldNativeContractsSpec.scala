/*
 * ReMoZ | manifest | CcsdsRiceFieldNativeContractsSpec
 *
 * - Match the selected UInt16 physical records exactly.
 * - Publish four exact generic reciprocal contracts.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  CodeBeat,
  EntropyBitBeat,
  RiceFieldFrameConfig,
  RiceRemainderFrameInfo,
  RiceUnaryFrameInfo
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks physical fields, semantic domains, inverses, and native graphs. */
class CcsdsRiceFieldNativeContractsSpec extends AnyFlatSpec {
  behavior of "CCSDS Rice field native contracts"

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

  it should "match the selected UInt16 physical records exactly" in {
    val format = ScalarFormat.UInt(16)
    val unary = CcsdsRiceFieldContracts.unaryEncoder(format)
    val remainder = CcsdsRiceFieldContracts.remainderEncoder(format)
    val rtlCfg = new RiceFieldFrameConfig(16, 63, 13)
    val rtlCode = new CodeBeat(1, 16)
    val rtlBit = new EntropyBitBeat
    val rtlUnaryInfo = new RiceUnaryFrameInfo(16, 63, 13)
    val rtlRemainderInfo = new RiceRemainderFrameInfo(16, 63, 13)

    assert(rtlCfg.elements.keySet == Set("frameId", "codeCount", "k"))
    assert(rtlCfg.frameId.getWidth == 16)
    assert(rtlCfg.codeCount.getWidth == 6)
    assert(rtlCfg.k.getWidth == 4)
    assert(rtlCode.elements.keySet ==
      Set("codes", "nCodes", "frameStart", "frameEnd"))
    assert(rtlBit.elements.keySet == Set("bit", "frameStart", "frameEnd"))
    assert(rtlUnaryInfo.bitCount.getWidth == 22)
    assert(rtlRemainderInfo.bitCount.getWidth == 10)

    assert(port(unary, PortDirection.Input, "cfg").payload ==
      CcsdsRiceFieldContracts.fieldConfig(format, 63, 13))
    assert(port(unary, PortDirection.Input, "in").payload ==
      CcsdsRiceFieldContracts.quotientFrame(format, 63, 13))
    assert(port(unary, PortDirection.Output, "out").payload ==
      CcsdsRiceFieldContracts.unaryBitFrame(format, 63, 13))
    assert(port(unary, PortDirection.Output, "info").payload ==
      CcsdsRiceFieldContracts.unaryInfo(format, 63, 13))
    assert(port(remainder, PortDirection.Input, "in").payload ==
      CcsdsRiceFieldContracts.remainderFrame(format, 63, 13))
    assert(port(remainder, PortDirection.Output, "out").payload ==
      CcsdsRiceFieldContracts.remainderBitFrame(format, 63, 13))
    assert(port(remainder, PortDirection.Output, "info").payload ==
      CcsdsRiceFieldContracts.remainderInfo(format, 63, 13))

    val unaryBindings = port(unary, PortDirection.Output, "out").payload
      .asInstanceOf[PayloadType.Record].parameters
      .map(item => item.name -> item.value).toMap
    val remainderBindings = port(remainder, PortDirection.Output, "out").payload
      .asInstanceOf[PayloadType.Record].parameters
      .map(item => item.name -> item.value).toMap
    assert(unaryBindings("max-bits") == "4128768")
    assert(unaryBindings("bit-order") == "msb-first")
    assert(remainderBindings("max-bits") == "819")
    assert(remainderBindings("bit-order") == "msb-first")
  }

  it should "publish four exact generic reciprocal contracts" in {
    val format = ScalarFormat.UInt(16)
    val unaryEncoder = CcsdsRiceFieldContracts.unaryEncoder(format)
    val unaryDecoder = CcsdsRiceFieldContracts.unaryDecoder(format)
    val remainderEncoder =
      CcsdsRiceFieldContracts.remainderEncoder(format)
    val remainderDecoder =
      CcsdsRiceFieldContracts.remainderDecoder(format)
    val contracts = Vector(
      unaryEncoder, unaryDecoder, remainderEncoder, remainderDecoder)

    contracts.foreach { contract =>
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}")
    }
    assert(unaryEncoder.inverse.contains(unaryDecoder.identity))
    assert(unaryDecoder.inverse.contains(unaryEncoder.identity))
    assert(remainderEncoder.inverse.contains(remainderDecoder.identity))
    assert(remainderDecoder.inverse.contains(remainderEncoder.identity))
    assert(unaryEncoder.maxOutputPerInput.isEmpty)
    assert(remainderEncoder.maxOutputPerInput.contains(13))
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)

    assert(port(unaryEncoder, PortDirection.Input, "in").payload !=
      port(remainderEncoder, PortDirection.Input, "in").payload)
    assert(port(unaryEncoder, PortDirection.Output, "out").description
      .contains("no inter-code padding"))
    assert(port(remainderEncoder, PortDirection.Output, "out").description
      .contains("k=0 emits no data frame"))
    assert(port(remainderDecoder, PortDirection.Output, "out").description
      .contains("k=0 generates canonical zero"))
  }

  it should "build direct fully native reciprocal data graphs" in {
    val unary = requireGraph(
      CcsdsRiceFieldContracts.unaryRoundTrip(ScalarFormat.UInt(16)))
    val remainder = requireGraph(
      CcsdsRiceFieldContracts.remainderRoundTrip(ScalarFormat.UInt(16)))

    Vector(unary, remainder).foreach { graph =>
      assert(graph.nodeCount == 2)
      assert(graph.edgeCount == 1)
      assert(graph.nativeNodeCount == 2)
      assert(graph.isFullyNative)
      assert(graph.edges.map(edge =>
        s"${edge.producer.instanceKey}.${edge.outputName}->" +
          s"${edge.consumer.instanceKey}.${edge.inputName}") ==
        Vector("encoder.out->decoder.in"))
    }
  }

  it should "connect unary bits directly to the existing framed MSB packer" in {
    val unary = CcsdsRiceFieldContracts.unaryEncoder(
      ScalarFormat.UInt(16), 63, 13)
    val packer = MsbHuffmanContracts.framedMsbEntropyBitToByte(
      maxBits = 4128768)
    assert(TypeCompatibility.ports(
      port(unary, PortDirection.Output, "out"),
      port(packer, PortDirection.Input, "in")
    ) == TypeCompatibility.Direct)
  }

  it should "reject signed, floating, null, and invalid elaboration domains" in {
    assertThrows[IllegalArgumentException](
      CcsdsRiceFieldContracts.unaryEncoder(ScalarFormat.SInt(16)))
    assertThrows[IllegalArgumentException](
      CcsdsRiceFieldContracts.unaryEncoder(ScalarFormat.binary32))
    assertThrows[IllegalArgumentException](
      CcsdsRiceFieldContracts.unaryEncoder(null))
    assertThrows[IllegalArgumentException](
      CcsdsRiceFieldContracts.unaryEncoder(
        ScalarFormat.UInt(16), maxCodes = 0))
    assertThrows[IllegalArgumentException](
      CcsdsRiceFieldContracts.unaryEncoder(
        ScalarFormat.UInt(16), maxK = 16))
  }
}
