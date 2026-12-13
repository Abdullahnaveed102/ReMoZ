/*
 * ReMoZ | storage | AddressedByteStore
 *
 * - Inputs: writeEnable, writeAddress, writeData, readEnable, readAddress.
 * - Outputs: readData (UInt), readValid (Bool).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._

/**
  * Phase-separated byte storage with a stable addressed-read contract.
  *
  * The register implementation provides a same-cycle read response and is useful
  * for small correctness configurations. The block-RAM implementation returns a
  * response one cycle after `readEnable`; clients use `readValid` rather than
  * depending on either latency. Reads and writes must not target the same address
  * in one cycle, which naturally holds for retain-then-replay format pipelines.
  */
class AddressedByteStore(
    val depth: Int,
    val useBlockRam: Boolean = false
) extends Module {
  require(depth >= 2)

  private val addressBits = math.max(1, log2Ceil(depth))

  val io = IO(new Bundle {
    val writeEnable  = Input(Bool())
    val writeAddress = Input(UInt(addressBits.W))
    val writeData    = Input(UInt(8.W))
    val readEnable   = Input(Bool())
    val readAddress  = Input(UInt(addressBits.W))
    val readData     = Output(UInt(8.W))
    val readValid    = Output(Bool())
  })

  when(io.writeEnable) {
    assert(io.writeAddress < depth.U,
      "AddressedByteStore write address exceeds configured depth")
  }
  when(io.readEnable) {
    assert(io.readAddress < depth.U,
      "AddressedByteStore read address exceeds configured depth")
  }
  assert(!(io.writeEnable && io.readEnable &&
    io.writeAddress === io.readAddress),
    "AddressedByteStore does not permit same-address read/write")

  if (useBlockRam) {
    val ram = Module(new ExplicitBlockRam1R1W(depth, 8))
    ram.io.writeEnable  := io.writeEnable
    ram.io.clock        := clock
    ram.io.writeAddress := io.writeAddress
    ram.io.writeData    := io.writeData
    ram.io.readEnable   := io.readEnable
    ram.io.readAddress  := io.readAddress
    io.readData         := ram.io.readData
    io.readValid        := RegNext(io.readEnable, false.B)
  } else {
    val storage = Reg(Vec(depth, UInt(8.W)))
    when(io.writeEnable) {
      storage(io.writeAddress) := io.writeData
    }
    io.readData  := storage(io.readAddress)
    io.readValid := io.readEnable
  }
}

object EmitAddressedByteStoreBlockRam65536 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AddressedByteStore(65536, useBlockRam = true),
    Array("--target-dir", "build/addressed_byte_store_bram_65536")
  )
}
