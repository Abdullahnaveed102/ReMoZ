/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockPayloadDecompressorAddressed
 *
 * - Inputs: command (Binary32OddLatticeBlockParseCommand), in (ByteBeat).
 * - Outputs: decision, reconstructed, error, busy.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chisel3.util._
import modularhwcomp.formats.binary32oddlattice.
  Binary32OddLatticeBlockPayloadParserAddressed
import modularhwcomp.protocol._
import modularhwcomp.manifest.{Bol1PhysicalComposition, Binary32OddLatticeBlockPayloadDecompressorAddressedInstanceGraphs}
import modularhwcomp.manifest.registry.ContractBoundModule
import modularhwcomp.manifest.schema.PortDirection

/**
  * Connected, block-atomic inverse of one exact BOL1 payload record.
  *
  * The strict byte parser owns every raw word, lattice code, and bypass word
  * until the addressed reconstructor has accepted a complete result and
  * replayed its final sample.  Consequently neither malformed bytes nor an
  * inconsistent addressed artifact can expose a partial reconstructed block.
  * The reconstructor returns the exact full-tag release to the parser; no
  * public owner-management port is needed at this composition boundary.
  *
  * This remains a per-block service.  A frame controller must parse the fixed
  * BOL1 header, derive each authoritative BlockTag, issue one command per
  * block, route the uninterrupted payload bytes, and abort the surrounding
  * frame after any error.  It is therefore intentionally not named or
  * contracted as a complete codec.
  */
class Binary32OddLatticeBlockPayloadDecompressorAddressed(
    val maxBlockSize: Int = 64,
    val checkPhysicalConnections: Boolean = true
) extends Module {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 addressed block decompressor capacity must be in [1, 64]"
  )

  val io = IO(new Bundle {
    val command = Flipped(Decoupled(
      new Binary32OddLatticeBlockParseCommand(maxBlockSize)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val decision = Decoupled(
      new Binary32OddLatticeReconstructionDecision(maxBlockSize))
    val reconstructed = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val wiring = new Bol1PhysicalComposition.Wiring(
    Binary32OddLatticeBlockPayloadDecompressorAddressedInstanceGraphs.connected64Identity,
    Bol1PhysicalComposition.inverseEntries(maxBlockSize), maxBlockSize,
    checkPhysicalConnections)
  private val parser = Module(
    new Binary32OddLatticeBlockPayloadParserAddressed(maxBlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("parser64").contract
    override def desiredName: String = "Binary32OddLatticeBlockPayloadParserAddressed"
  })
  private val reconstructor = Module(
    new Binary32OddLatticeBlockReconstructorAddressed(maxBlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("reconstructor64").contract
    override def desiredName: String = "Binary32OddLatticeBlockReconstructorAddressed"
  })

  parser.io.command <> io.command
  parser.io.in <> io.in

  wiring.connect(parser, parser.io.descriptor, "parser64", "descriptor",
    reconstructor, reconstructor.io.descriptor, "reconstructor64", "descriptor")
  wiring.connect(reconstructor, reconstructor.io.read, "reconstructor64", "read",
    parser, parser.io.read, "parser64", "read")
  wiring.connect(parser, parser.io.readOut, "parser64", "read_out",
    reconstructor, reconstructor.io.readOut, "reconstructor64", "read_out")
  wiring.connect(reconstructor, reconstructor.io.release, "reconstructor64", "release",
    parser, parser.io.release, "parser64", "release")
  wiring.externalIn(parser, parser.io.command, "parser64", "command", "authoritative enclosing block command")
  wiring.externalIn(parser, parser.io.in, "parser64", "in", "strict serialized block payload")
  wiring.externalOut(reconstructor, reconstructor.io.decision, "reconstructor64", "decision", "atomic reconstruction decision")
  wiring.externalOut(reconstructor, reconstructor.io.reconstructed, "reconstructor64", "reconstructed", "validated stored FP32 samples")
  Vector("parser64", "reconstructor64").foreach { key =>
    wiring.account(key, PortDirection.Output, "error", "parent priority diagnostic reduction")
    wiring.account(key, PortDirection.Output, "busy", "parent busy reduction")
  }
  private[modularhwcomp] val checkedPhysicalComposition = wiring.seal()

  io.decision <> reconstructor.io.decision
  io.reconstructed <> reconstructor.io.reconstructed

  // Parser and reconstructor diagnostics are mutually exclusive for a
  // correctly connected owner: parsing completes before addressed replay and
  // the reconstructor always returns the retained tag.  Keep a deterministic
  // priority if a defensive internal fault nevertheless coincides.
  io.error.valid := parser.io.error.valid || reconstructor.io.error.valid
  io.error.bits := Mux(
    reconstructor.io.error.valid,
    reconstructor.io.error.bits,
    parser.io.error.bits)
  io.busy := parser.io.busy || reconstructor.io.busy
}

/** Emits the connected block-64 strict BOL1 payload inverse boundary. */
object EmitBinary32OddLatticeBlockPayloadDecompressorAddressed64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeBlockPayloadDecompressorAddressed(
      maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_block_payload_decompressor_addressed64"
    )
  )
}
