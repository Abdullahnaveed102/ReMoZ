/*
 * ReMoZ | shared / lz | LzSourceByteStore
 *
 * Immutable frame-source storage for shared LZ tokenization.
 * - RTL emitter: EmitLzSourceByteStoreBlockRam65536.
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1W2RPhased

/**
  * Immutable frame-source storage for shared LZ tokenization.
  *
  * Loading uses one write port. After loading, two registered reads support a
  * current/candidate comparison, or port A alone supplies literal replay. The
  * register implementation is the combinational latency reference; the block
  * RAM implementation keeps the same addresses/data but returns reads after
  * one cycle. The controller owns phase exclusion and request scheduling.
  */
class LzSourceByteStore(
    val sourceBytes: Int = 64,
    val useBlockRam: Boolean = false
) extends Module {
  require(sourceBytes >= 2 && isPow2(sourceBytes))

  private val addressBits = log2Ceil(sourceBytes)

  val io = IO(new Bundle {
    val writeEnable = Input(Bool())
    val writeAddress = Input(UInt(addressBits.W))
    val writeData = Input(UInt(8.W))

    val readAEnable = Input(Bool())
    val readAAddress = Input(UInt(addressBits.W))
    val readAData = Output(UInt(8.W))
    val readAValid = Output(Bool())

    val readBEnable = Input(Bool())
    val readBAddress = Input(UInt(addressBits.W))
    val readBData = Output(UInt(8.W))
    val readBValid = Output(Bool())
  })

  if (useBlockRam) {
    val memory = Module(new ExplicitBlockRam1W2RPhased(sourceBytes, 8))
    val readAValidReg = RegInit(false.B)
    val readBValidReg = RegInit(false.B)

    memory.io.clock := clock
    memory.io.portAEnable := io.writeEnable || io.readAEnable
    memory.io.portAWrite := io.writeEnable
    memory.io.portAAddress := Mux(
      io.writeEnable, io.writeAddress, io.readAAddress)
    memory.io.portAWriteData := io.writeData
    memory.io.portBReadEnable := io.readBEnable
    memory.io.portBReadAddress := io.readBAddress

    assert(!(io.writeEnable && io.readAEnable),
      "LzSourceByteStore port A cannot read and write in one cycle")

    readAValidReg := io.readAEnable && !io.writeEnable
    readBValidReg := io.readBEnable
    io.readAData := memory.io.portAReadData
    io.readAValid := readAValidReg
    io.readBData := memory.io.portBReadData
    io.readBValid := readBValidReg
  } else {
    val memory = Reg(Vec(sourceBytes, UInt(8.W)))

    when(io.writeEnable) {
      memory(io.writeAddress) := io.writeData
    }
    io.readAData := memory(io.readAAddress)
    io.readAValid := io.readAEnable
    io.readBData := memory(io.readBAddress)
    io.readBValid := io.readBEnable
  }
}

object EmitLzSourceByteStoreBlockRam65536 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzSourceByteStore(65536, useBlockRam = true),
    Array("--target-dir", "build/lz_source_byte_store_bram_65536")
  )
}
