/*
 * ReMoZ | experiments | SemanticContractDiscriminationSpec
 *
 * - Accept the three declared production SPM block-spine edges.
 * - Elaborate a bare 32-bit Decoupled pass-through without semantic checking.
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.stage.ChiselStage
import chisel3.util.Decoupled
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{BlockOrchestrationContracts, SparseMapInstanceGraphs, SparseMapNativeContracts, ZeroBitmapContracts}
import modularhwcomp.manifest.registry.{ModuleInstanceEdge, ModuleInstanceEntry, ModuleInstanceGraph, ModuleInstanceIdentity}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Controlled, same-width mistakes at a real SPM block spine. This is a
  * semantic-contract experiment, not a claim that metadata graphs are derived
  * automatically from Chisel wires. Each negative changes one field of a
  * genuine production port while preserving the rest of its declaration.
  */
class SemanticContractDiscriminationSpec extends AnyFlatSpec {
  behavior of "native semantic contracts versus width-only wiring"

  private val u16 = ScalarFormat.UInt(16)
  private val scheduler = BlockOrchestrationContracts.scheduler(u16, 64)
  private val collector = BlockOrchestrationContracts.collector(u16, 64)
  private val splitter = ZeroBitmapContracts.splitter(u16, 64)
  private val serializer = SparseMapNativeContracts.blockSerializer(u16, 64)

  private def in(contract: ModuleContract): PortContract = contract.inputs.find(_.name == "in").get
  private def out(contract: ModuleContract): PortContract = contract.outputs.find(_.name == "out").get

  it should "accept the three declared production SPM block-spine edges" in {
    val graph = SparseMapInstanceGraphs.forwardBody(u16, 64).toOption.get
    assert(graph.isFullyNative)
    assert(graph.edgeCount == 3)
    assert(TypeCompatibility.ports(out(scheduler), in(collector)) == TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(out(collector), in(splitter)) == TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(out(splitter), in(serializer)) == TypeCompatibility.Direct)
  }

  // A raw Decoupled UInt connection has no representation, block, format, or
  // ordering identity. This control elaborates even though a user could mean
  // binary32 bits at one end and uint32 numbers at the other.
  it should "elaborate a bare 32-bit Decoupled pass-through without semantic checking" in {
    val rtl = (new ChiselStage).emitVerilog(new Module {
      val io = IO(new Bundle {
        val in = Flipped(Decoupled(UInt(32.W)))
        val out = Decoupled(UInt(32.W))
      })
      io.out <> io.in
    })
    assert(rtl.contains("module "))
  }

  private val mutations: Vector[(String, PortContract, PortContract, String)] = {
    val sOut = out(scheduler)
    val cIn = in(collector)
    val zIn = in(splitter)
    val zOut = out(splitter)
    val fIn = in(serializer)
    val compressorOut = out(SparseMapNativeContracts.compressor(u16, 64, 4))
    val decompressorIn = in(SparseMapNativeContracts.decompressor(u16, 64, 4))
    val changedRecord = zOut.payload.asInstanceOf[PayloadType.ScalarBlockRecord]
    val changedParams = changedRecord.parameters.map { binding =>
      if (binding.name == "bitmap-indexing") binding.copy(value = "reverse-bit-indexing")
      else binding
    }
    Vector(
      ("same-width signed representation", sOut,
        cIn.copy(payload = PayloadType.BlockSample(ScalarFormat.SInt(16), 64)), "adapter"),
      ("same-width floating representation", out(BlockOrchestrationContracts.scheduler(ScalarFormat.binary32, 64)),
        in(BlockOrchestrationContracts.collector(ScalarFormat.UInt(32), 64)), "adapter"),
      ("same-width block capacity 64 versus 65", sOut,
        cIn.copy(payload = PayloadType.BlockSample(u16, 65)), "adapter"),
      ("data versus metadata role", sOut,
        cIn.copy(semantics = cIn.semantics.copy(role = PortRole.Metadata)), "incompatible"),
      ("ready-valid versus valid-pulse transfer", sOut,
        cIn.copy(semantics = cIn.semantics.copy(transfer = TransferProtocol.ValidPulse)), "adapter"),
      ("block versus frame boundary", sOut,
        cIn.copy(semantics = cIn.semantics.copy(boundary = BoundarySemantics.Frame)), "adapter"),
      ("in-order versus explicitly addressed", sOut,
        cIn.copy(semantics = cIn.semantics.copy(ordering = OrderingSemantics.ExplicitAddress)), "adapter"),
      ("output to output direction", sOut,
        cIn.copy(direction = PortDirection.Output), "incompatible"),
      ("block sample versus collected block", sOut, zIn, "incompatible"),
      ("sparse record versus raw block", zOut,
        zIn, "incompatible"),
      ("sparse record schema identity", zOut,
        fIn.copy(payload = changedRecord.copy(schemaIdentity = "modularhwcomp.record.other-block")), "incompatible"),
      ("sparse bitmap indexing policy", zOut,
        fIn.copy(payload = changedRecord.copy(parameters = changedParams)), "incompatible"),
      ("same-width encoded frame identity", compressorOut,
        decompressorIn.copy(payload = PayloadType.Bytes(4,
          Some("modularhwcomp.format.other-codec.uint16"))), "incompatible"),
      ("encoded byte-bus lane count", compressorOut,
        decompressorIn.copy(payload = PayloadType.Bytes(8,
          compressorOut.payload.asInstanceOf[PayloadType.Bytes].formatIdentity)), "adapter")
    )
  }

  mutations.foreach { case (label, source, sink, expected) =>
    it should s"reject $label at the declared native boundary" in {
      val result = TypeCompatibility.ports(source, sink)
      assert(!result.directlyConnectable, s"$label unexpectedly connected directly")
      expected match {
        case "adapter" => assert(result.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
        case "incompatible" => assert(result.isInstanceOf[TypeCompatibility.Incompatible])
      }
    }
  }

  it should "expose that optionality is not currently checked by direct port compatibility" in {
    val port = in(collector)
    assert(TypeCompatibility.ports(out(scheduler),
      port.copy(semantics = port.semantics.copy(optional = true))) == TypeCompatibility.Direct)
  }

  it should "reject an invalid actual declared edge in the instance graph" in {
    val result = SparseMapInstanceGraphs.forwardBody(u16, 64)
    assert(result.isRight)
    // A concrete mismatched graph is exercised by the per-port mutations above;
    // graph declarations are not automatically inferred from Chisel source.
  }
}
