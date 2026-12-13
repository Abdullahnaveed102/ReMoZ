/*
 * ReMoZ | shared / lz | LzHistoryByteStore
 *
 * - Inputs: readEnable, readAddress, writeEnable, writeAddress, writeData.
 * - Outputs: readData (UInt), readValid (Bool).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W

/**
  * Physical byte-history store shared by LZ inverse paths.
  *
  * The register option provides a combinational read for compact behavioral
  * configurations. The block-RAM option provides a one-cycle registered read
  * and deliberately leaves overlap ordering to the replay scheduler, which
  * avoids undefined same-address read/write collisions.
  */
class LzHistoryByteStore(
    val historyBytes: Int = 64,
    val useBlockRam: Boolean = false
) extends Module {
  require(historyBytes >= 2 && isPow2(historyBytes))

  private val addressBits = log2Ceil(historyBytes)

  val io = IO(new Bundle {
    val readEnable = Input(Bool())
    val readAddress = Input(UInt(addressBits.W))
    val readData = Output(UInt(8.W))
    val readValid = Output(Bool())
    val writeEnable = Input(Bool())
    val writeAddress = Input(UInt(addressBits.W))
    val writeData = Input(UInt(8.W))
  })

  if (useBlockRam) {
    val memory = Module(new ExplicitBlockRam1R1W(historyBytes, 8))
    val readValidReg = RegInit(false.B)

    memory.io.clock := clock
    memory.io.readEnable := io.readEnable
    memory.io.readAddress := io.readAddress
    io.readData := memory.io.readData
    readValidReg := io.readEnable
    io.readValid := readValidReg
    memory.io.writeEnable := io.writeEnable
    memory.io.writeAddress := io.writeAddress
    memory.io.writeData := io.writeData
  } else {
    val memory = Reg(Vec(historyBytes, UInt(8.W)))

    io.readData := memory(io.readAddress)
    io.readValid := io.readEnable
    when(io.writeEnable) {
      memory(io.writeAddress) := io.writeData
    }
  }
}

object EmitLzHistoryByteStoreBlockRam65536 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzHistoryByteStore(65536, useBlockRam = true),
    Array("--target-dir", "build/lz_history_byte_store_bram_65536")
  )
}
