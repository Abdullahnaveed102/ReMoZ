/*
 * ReMoZ | coding | DenseSideSplitter
 *
 * - Input: in (DenseSideAtom).
 * - Outputs: dense (DenseSideDenseBeat), side (DenseSideValue), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Separates an atomic dense/optional-side decision into ordered streams.
  *
  * The dense branch is emitted for every input and the side branch only when
  * `needsSide` is true. A one-entry reservation tracks both handshakes, so
  * independent downstream stalls cannot duplicate a dense symbol or detach a
  * side value from its decision. Noncanonical atoms are consumed and reported
  * without releasing partial output.
  */
class DenseSideSplitter(
    val denseBits: Int,
    val sideBits: Int
) extends Module {
  require(denseBits >= 1)
  require(sideBits >= 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new DenseSideAtom(denseBits, sideBits)))
    val dense = Decoupled(new DenseSideDenseBeat(denseBits))
    val side = Decoupled(new DenseSideValue(sideBits))
    val error = Valid(StreamStatus())
  })

  val atomReg = Reg(new DenseSideAtom(denseBits, sideBits))
  val occupiedReg = RegInit(false.B)
  val densePendingReg = RegInit(false.B)
  val sidePendingReg = RegInit(false.B)

  val malformed = !io.in.bits.needsSide && io.in.bits.sideData =/= 0.U

  io.in.ready := !occupiedReg

  io.dense.valid := occupiedReg && densePendingReg
  io.dense.bits.data := atomReg.denseData
  io.dense.bits.needsSide := atomReg.needsSide
  io.dense.bits.frameStart := atomReg.frameStart
  io.dense.bits.frameEnd := atomReg.frameEnd

  io.side.valid := occupiedReg && sidePendingReg
  io.side.bits.data := atomReg.sideData

  io.error.valid := io.in.fire && malformed
  io.error.bits := StreamStatus.ProtocolViolation

  when(io.in.fire && !malformed) {
    atomReg := io.in.bits
    occupiedReg := true.B
    densePendingReg := true.B
    sidePendingReg := io.in.bits.needsSide
  }

  when(io.dense.fire) {
    densePendingReg := false.B
  }
  when(io.side.fire) {
    sidePendingReg := false.B
  }

  val denseCompletes = !densePendingReg || io.dense.fire
  val sideCompletes = !sidePendingReg || io.side.fire
  when(occupiedReg && denseCompletes && sideCompletes) {
    occupiedReg := false.B
    densePendingReg := false.B
    sidePendingReg := false.B
  }
}

/** Emits a representative seven-bit-code/UInt16-side splitter. */
object EmitDenseSideSplitter7x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseSideSplitter(7, 16),
    Array("--target-dir", "build/dense_side_splitter_7x16")
  )
}
