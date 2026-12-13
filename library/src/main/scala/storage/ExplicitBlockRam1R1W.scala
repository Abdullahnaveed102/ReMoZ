/*
 * ReMoZ | storage | ExplicitBlockRam1R1WModule
 *
 * - Inputs: clock, readEnable, readAddress, writeEnable, writeAddress, writeData.
 * - Output: readData (UInt).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util.{HasBlackBoxInline, log2Ceil}

/**
  * Explicit simple-dual-port synchronous memory for FPGA block-RAM inference.
  *
  * One read and one write may be issued on each clock. Read data is registered
  * and appears after the issuing edge; it remains stable while readEnable is
  * low. The caller must avoid same-address read/write collisions because this
  * primitive deliberately requests no collision-bypass logic.
  *
  * This is a physical implementation option, not a protocol-level storage
  * policy. Modules should keep it behind the same typed contract as their
  * behavioral memory so simulation and post-route resource comparisons remain
  * controlled.
  */
class ExplicitBlockRam1R1W(
    val depth: Int,
    val dataBits: Int
) extends BlackBox with HasBlackBoxInline {
  require(depth >= 2, "ExplicitBlockRam1R1W depth must be at least two")
  require(dataBits >= 1, "ExplicitBlockRam1R1W data width must be positive")

  private val addressBits = log2Ceil(depth)
  override def desiredName: String =
    s"ExplicitBlockRam1R1W_${depth}_${dataBits}"

  val io = IO(new Bundle {
    val clock = Input(Clock())
    val readEnable = Input(Bool())
    val readAddress = Input(UInt(addressBits.W))
    val readData = Output(UInt(dataBits.W))
    val writeEnable = Input(Bool())
    val writeAddress = Input(UInt(addressBits.W))
    val writeData = Input(UInt(dataBits.W))
  })

  setInline(
    s"${desiredName}.v",
    s"""
module ${desiredName} (
  input  wire                  clock,
  input  wire                  readEnable,
  input  wire [${addressBits - 1}:0] readAddress,
  output wire [${dataBits - 1}:0]    readData,
  input  wire                  writeEnable,
  input  wire [${addressBits - 1}:0] writeAddress,
  input  wire [${dataBits - 1}:0]    writeData
);
  (* ram_style = "block", rw_addr_collision = "no" *)
  reg [${dataBits - 1}:0] memory [0:${depth - 1}];
  reg [${dataBits - 1}:0] readDataReg;

  // Simulation checks sit at the actual primitive boundary. They deliberately
  // add no synthesized bypass logic and do not define a collision result.
`ifndef SYNTHESIS
  always @(posedge clock) begin
    if (readEnable && readAddress >= ${depth})
      $$fatal(1, "RAM_LEGAL_TRAFFIC: 1R1W read address out of range");
    if (writeEnable && writeAddress >= ${depth})
      $$fatal(1, "RAM_LEGAL_TRAFFIC: 1R1W write address out of range");
    if (readEnable && writeEnable && readAddress == writeAddress)
      $$fatal(1, "RAM_LEGAL_TRAFFIC: 1R1W same-address read/write");
  end
`endif

  always @(posedge clock) begin
    if (readEnable)
      readDataReg <= memory[readAddress];
    if (writeEnable)
      memory[writeAddress] <= writeData;
  end

  assign readData = readDataReg;
endmodule
"""
  )
}

/**
  * Chisel wrapper used for direct verification and standalone RTL emission.
  *
  * The actual memory remains in [[ExplicitBlockRam1R1W]] so Vivado sees the
  * canonical registered-read block-memory template without generated muxing.
  */
class ExplicitBlockRam1R1WModule(
    val depth: Int,
    val dataBits: Int
) extends Module {
  private val addressBits = log2Ceil(depth)
  val io = IO(new Bundle {
    val readEnable = Input(Bool())
    val readAddress = Input(UInt(addressBits.W))
    val readData = Output(UInt(dataBits.W))
    val writeEnable = Input(Bool())
    val writeAddress = Input(UInt(addressBits.W))
    val writeData = Input(UInt(dataBits.W))
  })

  private val memory = Module(new ExplicitBlockRam1R1W(depth, dataBits))
  memory.io.clock := clock
  memory.io.readEnable := io.readEnable
  memory.io.readAddress := io.readAddress
  io.readData := memory.io.readData
  memory.io.writeEnable := io.writeEnable
  memory.io.writeAddress := io.writeAddress
  memory.io.writeData := io.writeData
}

/** Emits a representative 4,096 x 32-bit explicit block-memory primitive. */
object EmitExplicitBlockRam1R1W4096x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ExplicitBlockRam1R1WModule(4096, 32),
    Array("--target-dir", "build/explicit_block_ram_1r1w_4096x32")
  )
}
