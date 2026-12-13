/*
 * ReMoZ | coding | DenseSideJoiner
 *
 * - Inputs: dense (DenseSideDenseBeat), side (DenseSideValue).
 * - Output: out (DenseSideAtom).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Reassembles an always-present dense stream and an ordered sparse side stream.
  *
  * A dense beat with `needsSide` false never consumes the side input and emits
  * canonical zero side data. A side-requiring beat waits until both inputs and
  * the output can transfer atomically. The enclosing frame parser remains
  * responsible for checking total dense and side counts.
  */
class DenseSideJoiner(
    val denseBits: Int,
    val sideBits: Int
) extends Module {
  require(denseBits >= 1)
  require(sideBits >= 1)

  val io = IO(new Bundle {
    val dense = Flipped(Decoupled(new DenseSideDenseBeat(denseBits)))
    val side = Flipped(Decoupled(new DenseSideValue(sideBits)))
    val out = Decoupled(new DenseSideAtom(denseBits, sideBits))
  })

  val needsSide = io.dense.bits.needsSide
  val operandsAvailable = io.dense.valid && (!needsSide || io.side.valid)

  io.out.valid := operandsAvailable
  io.out.bits.denseData := io.dense.bits.data
  io.out.bits.needsSide := needsSide
  io.out.bits.sideData := Mux(needsSide, io.side.bits.data, 0.U)
  io.out.bits.frameStart := io.dense.bits.frameStart
  io.out.bits.frameEnd := io.dense.bits.frameEnd

  io.dense.ready := io.out.ready && (!needsSide || io.side.valid)
  io.side.ready := io.dense.valid && needsSide && io.out.ready
}

/** Emits a representative seven-bit-code/UInt16-side joiner. */
object EmitDenseSideJoiner7x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseSideJoiner(7, 16),
    Array("--target-dir", "build/dense_side_joiner_7x16")
  )
}
