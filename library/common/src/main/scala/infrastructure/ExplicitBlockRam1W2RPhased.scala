/*
 * ReMoZ | infrastructure | ExplicitBlockRam1W2RPhased
 *
 * - Inputs: clock, portAEnable, portAWrite, portAAddress, portAWriteData,
 *   portBReadEnable, portBReadAddress.
 * - Outputs: portAReadData (UInt), portBReadData (UInt).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util.{HasBlackBoxInline, log2Ceil}

/**
  * Explicit true-dual-port block RAM for phase-separated load and dual-read use.
  *
  * Port A either writes or reads in a cycle; port B is read-only. Thus the
  * memory supports one write during a load phase or two independent reads
  * during a replay phase, but deliberately does not promise three concurrent
  * accesses. Both read outputs are registered and appear one cycle later.
  */
class ExplicitBlockRam1W2RPhased(
    val depth: Int,
    val dataBits: Int
) extends BlackBox with HasBlackBoxInline {
  require(depth >= 2)
  require(dataBits >= 1)

  private val addressBits = log2Ceil(depth)
  override def desiredName: String =
    s"ExplicitBlockRam1W2RPhased_${depth}_${dataBits}"

  val io = IO(new Bundle {
    val clock = Input(Clock())
    val portAEnable = Input(Bool())
    val portAWrite = Input(Bool())
    val portAAddress = Input(UInt(addressBits.W))
    val portAWriteData = Input(UInt(dataBits.W))
    val portAReadData = Output(UInt(dataBits.W))
    val portBReadEnable = Input(Bool())
    val portBReadAddress = Input(UInt(addressBits.W))
    val portBReadData = Output(UInt(dataBits.W))
  })

  setInline(
    s"${desiredName}.v",
    s"""
module ${desiredName} (
  input  wire                       clock,
  input  wire                       portAEnable,
  input  wire                       portAWrite,
  input  wire [${addressBits - 1}:0] portAAddress,
  input  wire [${dataBits - 1}:0]    portAWriteData,
  output wire [${dataBits - 1}:0]    portAReadData,
  input  wire                       portBReadEnable,
  input  wire [${addressBits - 1}:0] portBReadAddress,
  output wire [${dataBits - 1}:0]    portBReadData
);
  (* ram_style = "block", rw_addr_collision = "no" *)
  reg [${dataBits - 1}:0] memory [0:${depth - 1}];
  reg [${dataBits - 1}:0] portAReadDataReg;
  reg [${dataBits - 1}:0] portBReadDataReg;

`ifndef SYNTHESIS
  always @(posedge clock) begin
    if (portAEnable && portAAddress >= ${depth})
      $$fatal(1, "RAM_LEGAL_TRAFFIC: phased port A address out of range");
    if (portBReadEnable && portBReadAddress >= ${depth})
      $$fatal(1, "RAM_LEGAL_TRAFFIC: phased port B address out of range");
    if (portAEnable && portAWrite && portBReadEnable)
      $$fatal(1, "RAM_LEGAL_TRAFFIC: phased write/read phase overlap");
  end
`endif

  always @(posedge clock) begin
    if (portAEnable) begin
      if (portAWrite)
        memory[portAAddress] <= portAWriteData;
      else
        portAReadDataReg <= memory[portAAddress];
    end
    if (portBReadEnable)
      portBReadDataReg <= memory[portBReadAddress];
  end

  assign portAReadData = portAReadDataReg;
  assign portBReadData = portBReadDataReg;
endmodule
"""
  )
}
