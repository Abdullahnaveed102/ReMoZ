/*
 * ReMoZ | characterization | AddressedByteStoreQualificationHarness
 *
 * - Inputs: writeEnable, writeAddress, writeData, readEnable, readAddress.
 * - Outputs: readData (UInt), readValid (Bool).
 */

package modularhwcomp.characterization

import chisel3._
import chisel3.util.log2Ceil
import modularhwcomp.infrastructure.AddressedByteStore

/**
  * Lawful OOC timing harness for the public addressed byte store.
  *
  * A bare block-RAM store has direct package-port-to-RAM address paths. In an
  * out-of-context route those ports have no physical upstream registers, so a
  * zero-delay interface model can report artificial minimum-delay failures that
  * the connected design would hold-fix. This harness registers every command
  * field and the response, while preserving addresses, data, enables, ordering,
  * and the public store's `readValid` meaning. The added boundary latency belongs
  * to this characterization harness, not to `AddressedByteStore` itself.
  */
class AddressedByteStoreQualificationHarness(
    val depth: Int,
    val useBlockRam: Boolean = true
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

  val store = Module(new AddressedByteStore(depth, useBlockRam))
  store.io.writeEnable  := RegNext(io.writeEnable, false.B)
  store.io.writeAddress := RegNext(io.writeAddress, 0.U)
  store.io.writeData    := RegNext(io.writeData, 0.U)
  store.io.readEnable   := RegNext(io.readEnable, false.B)
  store.io.readAddress  := RegNext(io.readAddress, 0.U)

  io.readData  := RegNext(store.io.readData, 0.U)
  io.readValid := RegNext(store.io.readValid, false.B)
}

object EmitAddressedByteStoreQualificationHarness4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AddressedByteStoreQualificationHarness(4096, useBlockRam = true),
    Array(
      "--target-dir",
      "build/reusable_characterization/addressed_byte_store_harness_bram_4096"
    )
  )
}
