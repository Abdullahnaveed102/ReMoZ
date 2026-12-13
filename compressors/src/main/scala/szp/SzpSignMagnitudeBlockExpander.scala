/*
 * ReMoZ | szp | SzpSignMagnitudeBlockExpander
 *
 * - Input: in (SzpAnalyzedBlock).
 * - Output: out (SzpSignMagnitudeBeat).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Releases one canonical sign/magnitude delta per cycle from a complete block. */
class SzpSignMagnitudeBlockExpander(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1)

  private val indexBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SzpAnalyzedBlock(maxBlockSize)))
    val out = Decoupled(new SzpSignMagnitudeBeat)
  })

  val blockReg = Reg(new SzpAnalyzedBlock(maxBlockSize))
  val activeReg = RegInit(false.B)
  val indexReg = RegInit(0.U(indexBits.W))
  val finalItem = indexReg === (blockReg.tag.itemCount - 1.U)

  io.in.ready            := !activeReg
  io.out.valid           := activeReg
  io.out.bits.sign       := blockReg.signs(indexReg)
  io.out.bits.magnitude  := blockReg.magnitudes(indexReg)
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd   := blockReg.tag.lastBlock && finalItem

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SzpSignMagnitudeBlockExpander: itemCount is outside the bounded block")
    blockReg  := io.in.bits
    activeReg := true.B
    indexReg  := 0.U
  }

  when(io.out.fire) {
    when(finalItem) {
      activeReg := false.B
      indexReg  := 0.U
    }.otherwise {
      indexReg := indexReg + 1.U
    }
  }
}

object EmitSzpSignMagnitudeBlockExpander extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignMagnitudeBlockExpander(64),
    Array("--target-dir", "build/szp_sign_magnitude_block_expander")
  )
}
