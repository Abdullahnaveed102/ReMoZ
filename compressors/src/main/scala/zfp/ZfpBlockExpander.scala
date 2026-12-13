/*
 * ReMoZ | zfp | ZfpBlockExpander
 *
 * - Input: in (ZfpInt32SpatialBlock).
 * - Output: out (SampleBeat).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{SampleBeat, ZfpInt32SpatialBlock}

/**
  * Emits only the real samples from a reconstructed zfp spatial block.
  *
  * The stored `itemCount` removes the collector's final-block padding.  Block
  * identity determines frame markers, and the retained record stays stable
  * while the scalar output is backpressured.
  */
class ZfpBlockExpander extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32SpatialBlock))
    val out = Decoupled(new SampleBeat(1, 32))
  })

  val blockReg    = Reg(new ZfpInt32SpatialBlock)
  val positionReg = RegInit(0.U(2.W))
  val busyReg     = RegInit(false.B)

  io.in.ready            := !busyReg
  io.out.valid           := busyReg
  io.out.bits.samples(0) := blockReg.values(positionReg)
  io.out.bits.nSamples   := 1.U
  io.out.bits.frameStart := blockReg.tag.blockIndex === 0.U && positionReg === 0.U
  io.out.bits.frameEnd   := blockReg.tag.lastBlock &&
    positionReg === (blockReg.tag.itemCount - 1.U)

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpBlockExpander: itemCount must be between one and four")
    blockReg    := io.in.bits
    positionReg := 0.U
    busyReg     := true.B
  }

  when(io.out.fire) {
    when(positionReg === (blockReg.tag.itemCount - 1.U)) {
      positionReg := 0.U
      busyReg     := false.B
    }.otherwise {
      positionReg := positionReg + 1.U
    }
  }
}

object EmitZfpBlockExpander extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpBlockExpander,
    Array("--target-dir", "build/zfp_block_expander")
  )
}
