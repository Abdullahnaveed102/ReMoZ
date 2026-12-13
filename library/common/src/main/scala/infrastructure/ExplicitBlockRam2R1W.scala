/*
 * ReMoZ | infrastructure | ExplicitBlockRam2R1W
 *
 * - Inputs: clock, readEnable0, readAddress0, readEnable1, readAddress1, writeEnable,
 *   writeAddress, writeData.
 * - Outputs: readData0 (UInt), readData1 (UInt).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util.{HasBlackBoxInline, log2Ceil}

/**
  * Explicit true-dual-port block memory used as two reads or one write.
  *
  * Both registered read ports may issue together. The single write is only
  * legal when neither read is enabled; callers enforce that phase separation.
  * This matches dependency-driven feedback stores, where operand collection
  * and reconstructed-value commit never occupy the same cycle, and exposes
  * the FPGA BRAM's second port without replicating the stored frame.
  */
class ExplicitBlockRam2R1W(
    val depth: Int,
    val dataBits: Int
) extends BlackBox with HasBlackBoxInline {
  require(depth >= 2, "ExplicitBlockRam2R1W depth must be at least two")
  require(dataBits >= 1, "ExplicitBlockRam2R1W width must be positive")

  private val addressBits = log2Ceil(depth)
  override def desiredName: String =
    s"ExplicitBlockRam2R1W_${depth}_${dataBits}"

  val io = IO(new Bundle {
    val clock = Input(Clock())
    val readEnable0 = Input(Bool())
    val readAddress0 = Input(UInt(addressBits.W))
    val readData0 = Output(UInt(dataBits.W))
    val readEnable1 = Input(Bool())
    val readAddress1 = Input(UInt(addressBits.W))
    val readData1 = Output(UInt(dataBits.W))
    val writeEnable = Input(Bool())
    val writeAddress = Input(UInt(addressBits.W))
    val writeData = Input(UInt(dataBits.W))
  })

  setInline(
    s"${desiredName}.v",
    s"""
module ${desiredName} (
  input  wire clock,
  input  wire readEnable0,
  input  wire [${addressBits - 1}:0] readAddress0,
  output wire [${dataBits - 1}:0] readData0,
  input  wire readEnable1,
  input  wire [${addressBits - 1}:0] readAddress1,
  output wire [${dataBits - 1}:0] readData1,
  input  wire writeEnable,
  input  wire [${addressBits - 1}:0] writeAddress,
  input  wire [${dataBits - 1}:0] writeData
);
  (* ram_style = "block", rw_addr_collision = "no" *)
  reg [${dataBits - 1}:0] memory [0:${depth - 1}];
  reg [${dataBits - 1}:0] readDataReg0;
  reg [${dataBits - 1}:0] readDataReg1;

`ifndef SYNTHESIS
  always @(posedge clock) begin
    if (readEnable0 && readAddress0 >= ${depth})
      $$fatal(1, "RAM_LEGAL_TRAFFIC: 2R1W read port 0 out of range");
    if (readEnable1 && readAddress1 >= ${depth})
      $$fatal(1, "RAM_LEGAL_TRAFFIC: 2R1W read port 1 out of range");
    if (writeEnable && writeAddress >= ${depth})
      $$fatal(1, "RAM_LEGAL_TRAFFIC: 2R1W write address out of range");
    if (writeEnable && (readEnable0 || readEnable1))
      $$fatal(1, "RAM_LEGAL_TRAFFIC: 2R1W write/read phase overlap");
  end
`endif

  always @(posedge clock) begin
    if (writeEnable)
      memory[writeAddress] <= writeData;
    else if (readEnable0)
      readDataReg0 <= memory[readAddress0];
  end

  always @(posedge clock) begin
    if (readEnable1)
      readDataReg1 <= memory[readAddress1];
  end

  assign readData0 = readDataReg0;
  assign readData1 = readDataReg1;
endmodule
"""
  )
}

/** Emits the production SZ3 feedback-memory geometry for direct linting. */
object EmitExplicitBlockRam2R1W4096x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Module {
      val io = IO(new Bundle {
        val readEnable0 = Input(Bool())
        val readAddress0 = Input(UInt(12.W))
        val readData0 = Output(UInt(32.W))
        val readEnable1 = Input(Bool())
        val readAddress1 = Input(UInt(12.W))
        val readData1 = Output(UInt(32.W))
        val writeEnable = Input(Bool())
        val writeAddress = Input(UInt(12.W))
        val writeData = Input(UInt(32.W))
      })
      private val memory = Module(new ExplicitBlockRam2R1W(4096, 32))
      memory.io.clock := clock
      memory.io.readEnable0 := io.readEnable0
      memory.io.readAddress0 := io.readAddress0
      io.readData0 := memory.io.readData0
      memory.io.readEnable1 := io.readEnable1
      memory.io.readAddress1 := io.readAddress1
      io.readData1 := memory.io.readData1
      memory.io.writeEnable := io.writeEnable
      memory.io.writeAddress := io.writeAddress
      memory.io.writeData := io.writeData
    },
    Array("--target-dir", "build/explicit_block_ram_2r1w_4096x32")
  )
}
