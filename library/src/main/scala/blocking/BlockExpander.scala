/*
 * ReMoZ | blocking | BlockExpander
 *
 * - Input: in (SampleBlock).
 * - Output: out (SampleBeat).
 */

package modularhwcomp.blocking

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{SampleBeat, SampleBlock}

/**
  * Converts a complete reconstructed block back to scalar sample beats.
  *
  * Only `itemCount` lanes are emitted, so padding used by a bounded internal
  * block never escapes into the reconstructed frame. The block and frame tags
  * determine output framing and remain stable while downstream is stalled.
  */
class BlockExpander(val sampleBits: Int = 32, val maxBlockSize: Int = 64) extends Module {
  require(sampleBits >= 1, "BlockExpander sampleBits must be positive")
  require(maxBlockSize >= 1, "BlockExpander maxBlockSize must be positive")

  private val positionWidth = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
  })

  val blockReg    = Reg(new SampleBlock(maxBlockSize, sampleBits))
  val positionReg = RegInit(0.U(positionWidth.W))
  val busyReg     = RegInit(false.B)

  io.in.ready           := !busyReg
  io.out.valid          := busyReg
  io.out.bits.samples(0) := blockReg.samples(positionReg)
  io.out.bits.nSamples   := 1.U
  io.out.bits.frameStart := blockReg.tag.blockIndex === 0.U && positionReg === 0.U
  io.out.bits.frameEnd   := blockReg.tag.lastBlock &&
    positionReg === (blockReg.tag.itemCount - 1.U)

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BlockExpander: itemCount is outside the bounded block")
    blockReg    := io.in.bits
    positionReg := 0.U
    busyReg     := true.B
  }

  when(io.out.fire) {
    when(positionReg === (blockReg.tag.itemCount - 1.U)) {
      busyReg     := false.B
      positionReg := 0.U
    }.otherwise {
      positionReg := positionReg + 1.U
    }
  }
}
