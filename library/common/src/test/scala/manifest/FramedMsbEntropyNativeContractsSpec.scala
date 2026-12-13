/*
 * ReMoZ | manifest | FramedMsbEntropyNativeContractsSpec
 *
 * - Match the identity-only config and every physical data field.
 * - Declare exact forward-only reservation and recovery behavior.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  ByteBeat,
  EntropyBitBeat,
  EntropyBitPackConfig,
  EntropyByteFrameInfo
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the self-terminating MSB entropy materialization boundary. */
class FramedMsbEntropyNativeContractsSpec extends AnyFlatSpec {
  behavior of "native framed MSB bit-to-byte contract"

  private def input(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.inputs.find(_.name == name).getOrElse(
    fail(contract.identity.toString + " has no input named " + name)
  )

  private def output(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.outputs.find(_.name == name).getOrElse(
    fail(contract.identity.toString + " has no output named " + name)
  )

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      issue.code + ": " + issue.message).mkString("; ")),
    identity
  )

  it should "match the identity-only config and every physical data field" in {
    val contract =
      MsbHuffmanContracts.framedMsbEntropyBitToByte(576, 12)
    val rtlCfg = new EntropyBitPackConfig(12)
    val rtlIn = new EntropyBitBeat
    val rtlOut = new ByteBeat(1)
    val rtlInfo = new EntropyByteFrameInfo(576, 12)

    assert(contract.inputs.map(_.name) == Vector("cfg", "in"))
    assert(contract.outputs.map(_.name) == Vector("out", "info", "error"))
    assert(rtlCfg.elements.keySet == Set("frameId"))
    assert(rtlCfg.frameId.getWidth == 12)
    assert(rtlIn.elements.keySet == Set("bit", "frameStart", "frameEnd"))
    assert(rtlOut.elements.keySet ==
      Set("data", "nBytes", "frameStart", "frameEnd"))
    assert(rtlInfo.elements.keySet == Set("frameId", "bitCount", "byteCount"))
    assert(rtlInfo.frameId.getWidth == 12)
    assert(rtlInfo.bitCount.getWidth == 10)
    assert(rtlInfo.byteCount.getWidth == 7)

    val cfg = MsbHuffmanContracts.entropyBitPackConfig(12)
    val bits = MsbHuffmanContracts.entropyBitFrame(576)
    val bytes = MsbHuffmanContracts.entropyByteFrame(72)
    val info = MsbHuffmanContracts.entropyByteFrameInfo(576, 12)
    assert(input(contract, "cfg").payload == cfg)
    assert(input(contract, "in").payload == bits)
    assert(output(contract, "out").payload == bytes)
    assert(output(contract, "info").payload == info)

    val cfgBindings = cfg.parameters.map(binding =>
      binding.name -> binding.value).toMap
    assert(cfgBindings == Map("frame-id-bits" -> "12"))
    assert(!cfgBindings.contains("max-bits"))
    assert(!cfgBindings.contains("bit-count-bits"))
  }

  it should "declare exact forward-only reservation and recovery behavior" in {
    val contract =
      MsbHuffmanContracts.framedMsbEntropyBitToByte(576, 12)
    val configSemantics = PortSemantics(
      PortRole.Configuration,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Configuration,
      OrderingSemantics.InOrder
    )
    val dataSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )
    val metadataSemantics = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )
    val errorSemantics = PortSemantics(
      PortRole.Status,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )

    assert(contract.identity == MsbHuffmanContracts.framedBitToByteIdentity)
    assert(contract.category == ModuleCategory.InterfaceAdapter)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(2))
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.legacy.isEmpty)
    assert(input(contract, "cfg").semantics == configSemantics)
    assert(input(contract, "in").semantics == dataSemantics)
    assert(output(contract, "out").semantics == dataSemantics)
    assert(output(contract, "info").semantics == metadataSemantics)
    assert(output(contract, "error").semantics == errorSemantics)
    assert(output(contract, "error").payload ==
      PayloadType.Record("modularhwcomp.record.stream-status"))
    assert(parameters(contract) == Map(
      "frame-id-bits" -> "12",
      "max-bits" -> "576"
    ))
    assert(CategoryContractPolicy.validate(contract).isEmpty)
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)

    assert(input(contract, "cfg").description.contains("frame identity only"))
    assert(input(contract, "in").description.contains(
      "8 bits per 9 cycles"))
    assert(output(contract, "out").description.contains(
      "already accepted complete bytes are not rolled back"))
    assert(output(contract, "info").description.contains(
      "inferred exact bitCount"))
    assert(output(contract, "error").description.contains(
      "capacity priority"))
    assert(output(contract, "error").description.contains(
      "accepted during the pulse"))
  }

  it should "build only the truthful two-node forward prefix-pack spine" in {
    val graph = requireGraph(
      MsbHuffmanInstanceGraphs.framedPrefixPackSpine(
        symbolBits = 8,
        maxFrameSymbols = 64,
        maxCodeEntries = 16,
        maxCodeBits = 9,
        frameIdBits = 12,
        validateCodebook = true
      )
    )
    val entries = graph.registry.identities.flatMap(graph.registry.entry)
      .map(item => item.identity.instanceKey -> item).toMap

    assert(graph.identity ==
      MsbHuffmanInstanceGraphs.framedPrefixPackSpineIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.isFullyNative)
    assert(entries.keySet == Set("prefix-encoder", "framed-bit-to-byte"))
    assert(entries("prefix-encoder").contract.identity ==
      MsbHuffmanContracts.prefixEncoderIdentity)
    assert(entries("framed-bit-to-byte").contract.identity ==
      MsbHuffmanContracts.framedBitToByteIdentity)
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName
    ) == Vector("prefix-encoder.out->framed-bit-to-byte.in"))
    assert(TypeCompatibility.ports(
      output(entries("prefix-encoder").contract, "out"),
      input(entries("framed-bit-to-byte").contract, "in")
    ) == TypeCompatibility.Direct)
    assert(entries("framed-bit-to-byte").contract.inverse.isEmpty)
  }

  it should "reject unsafe capacities and distinguish physical instances" in {
    assertThrows[IllegalArgumentException] {
      MsbHuffmanContracts.framedMsbEntropyBitToByte(0)
    }
    assertThrows[IllegalArgumentException] {
      MsbHuffmanContracts.framedMsbEntropyBitToByte(Int.MaxValue)
    }
    assertThrows[IllegalArgumentException] {
      MsbHuffmanContracts.framedMsbEntropyBitToByte(8, frameIdBits = 0)
    }

    val base = MsbHuffmanContracts.framedMsbEntropyBitToByte(576, 12)
    val otherBits = MsbHuffmanContracts.framedMsbEntropyBitToByte(512, 12)
    val otherFrameId = MsbHuffmanContracts.framedMsbEntropyBitToByte(576, 16)
    assert(!TypeCompatibility.payload(
      input(base, "in").payload,
      input(otherBits, "in").payload).directlyConnectable)
    assert(!TypeCompatibility.payload(
      input(base, "cfg").payload,
      input(otherFrameId, "cfg").payload).directlyConnectable)
    assert(ModuleInstanceIdentity.requireForContract("base", base).parameterSet !=
      ModuleInstanceIdentity.requireForContract("bits", otherBits).parameterSet)
  }
}
