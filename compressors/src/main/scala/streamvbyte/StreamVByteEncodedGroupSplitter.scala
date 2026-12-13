/*
 * ReMoZ | streamvbyte | StreamVByteEncodedGroupSplitter
 *
 * - Input: in (StreamVByteEncodedGroup).
 * - Outputs: key (StreamVByteKeyGroup), data (StreamVByteDataGroup).
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Splits one reconstructed encoded group into independently stalled key/data.
  *
  * A one-record holding register tracks consumption of each output separately,
  * so neither branch can duplicate or drop its half when the parser and value
  * assembler apply different backpressure.
  */
class StreamVByteEncodedGroupSplitter extends Module {
  val io = IO(new Bundle {
    val in   = Flipped(Decoupled(new StreamVByteEncodedGroup))
    val key  = Decoupled(new StreamVByteKeyGroup)
    val data = Decoupled(new StreamVByteDataGroup)
  })

  val recordReg = Reg(new StreamVByteEncodedGroup)
  val occupiedReg = RegInit(false.B)
  val keyPendingReg = RegInit(false.B)
  val dataPendingReg = RegInit(false.B)

  io.in.ready := !occupiedReg

  io.key.valid           := occupiedReg && keyPendingReg
  io.key.bits.key        := recordReg.key
  io.key.bits.nValues    := recordReg.nValues
  io.key.bits.frameStart := recordReg.frameStart
  io.key.bits.frameEnd   := recordReg.frameEnd

  io.data.valid           := occupiedReg && dataPendingReg
  io.data.bits.payload    := recordReg.payload
  io.data.bits.nBytes     := recordReg.nBytes
  io.data.bits.nValues    := recordReg.nValues
  io.data.bits.frameStart := recordReg.frameStart
  io.data.bits.frameEnd   := recordReg.frameEnd

  when(io.in.fire) {
    recordReg      := io.in.bits
    occupiedReg    := true.B
    keyPendingReg  := true.B
    dataPendingReg := true.B
  }

  when(io.key.fire) {
    keyPendingReg := false.B
  }
  when(io.data.fire) {
    dataPendingReg := false.B
  }

  val keyCompletes = !keyPendingReg || io.key.fire
  val dataCompletes = !dataPendingReg || io.data.fire
  when(occupiedReg && keyCompletes && dataCompletes) {
    occupiedReg    := false.B
    keyPendingReg  := false.B
    dataPendingReg := false.B
  }
}

/** Emits the encoded-group splitter for RTL inspection. */
object EmitStreamVByteEncodedGroupSplitter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteEncodedGroupSplitter,
    Array("--target-dir", "build/streamvbyte_encoded_group_splitter")
  )
}
