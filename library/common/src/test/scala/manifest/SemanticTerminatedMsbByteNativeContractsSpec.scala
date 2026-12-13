/*
 * ReMoZ | manifest | SemanticTerminatedMsbByteNativeContractsSpec
 *
 * - Match the selected 8,224-byte RTL shape.
 * - Publish a strict exact generic adapter contract.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  ByteBeat, EntropyBitBeat, EntropyByteCountConfig, EntropyByteFrameInfo
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks every physical field and semantic promise of the native boundary. */
class SemanticTerminatedMsbByteNativeContractsSpec extends AnyFlatSpec {
  behavior of "semantic-terminated MSB byte native contract"

  private def port(
      contract: ModuleContract,
      direction: PortDirection,
      name: String): PortContract = contract.ports.find(item =>
    item.direction == direction && item.name == name).getOrElse(
    fail(s"${contract.identity} has no $direction port $name"))

  it should "match the selected 8,224-byte RTL shape" in {
    val cfg = new EntropyByteCountConfig(8224, 16)
    val in = new ByteBeat(1)
    val out = new EntropyBitBeat
    val info = new EntropyByteFrameInfo(65792, 16)

    assert(cfg.elements.keySet == Set("frameId", "byteCount"))
    assert(cfg.byteCount.getWidth == 14)
    assert(in.data.getWidth == 8)
    assert(out.elements.keySet == Set("bit", "frameStart", "frameEnd"))
    assert(info.bitCount.getWidth == 17)
    assert(info.byteCount.getWidth == 14)
  }

  it should "publish a strict exact generic adapter contract" in {
    val contract = SemanticTerminatedMsbByteContracts.contract(8224, 16)
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.InterfaceAdapter)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(8))
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(CategoryContractPolicy.validate(contract).isEmpty)
    assert(ModuleRegistry.build(Vector(RegistryEntry(contract))).isRight)

    assert(port(contract, PortDirection.Input, "cfg").payload ==
      SemanticTerminatedMsbByteContracts.byteCountConfig(8224, 16))
    assert(port(contract, PortDirection.Input, "in").payload ==
      MsbHuffmanContracts.entropyByteFrame(8224))
    assert(port(contract, PortDirection.Output, "out").payload ==
      MsbHuffmanContracts.entropyBitFrame(65792))
    assert(port(contract, PortDirection.Output, "info").payload ==
      MsbHuffmanContracts.entropyByteFrameInfo(65792, 16))
    assert(port(contract, PortDirection.Input, "logical_end").semantics ==
      PortSemantics(
        PortRole.Sideband, TransferProtocol.Combinational,
        BoundarySemantics.Beat, OrderingSemantics.InOrder))
  }

  it should "reject unsafe capacities and distinguish physical profiles" in {
    assertThrows[IllegalArgumentException](
      SemanticTerminatedMsbByteContracts.contract(0))
    assertThrows[IllegalArgumentException](
      SemanticTerminatedMsbByteContracts.contract(Int.MaxValue))
    assertThrows[IllegalArgumentException](
      SemanticTerminatedMsbByteContracts.contract(8, 0))

    val base = SemanticTerminatedMsbByteContracts.contract(8224, 16)
    val other = SemanticTerminatedMsbByteContracts.contract(1024, 16)
    assert(port(base, PortDirection.Input, "cfg").payload !=
      port(other, PortDirection.Input, "cfg").payload)
    assert(port(base, PortDirection.Input, "in").payload !=
      port(other, PortDirection.Input, "in").payload)
  }
}
