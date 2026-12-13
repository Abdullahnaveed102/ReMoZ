/*
 * ReMoZ | blocking | BlockScheduler
 *
 * - Inputs: cfg (BlockConfig), in (SampleBeat).
 * - Output: out (BlockSample).
 */

package modularhwcomp.blocking

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{BlockConfig, BlockSample, SampleBeat}

/**
  * Divides a scalar sample frame into runtime-sized blocks.
  *
  * Configuration is accepted once before the frame and remains latched until
  * its final sample transfers. The scheduler adds block start/end markers and
  * monotonic block indices without buffering or modifying sample data. A short
  * final block is closed by frameEnd.
  */
class BlockScheduler(val sampleBits: Int = 32, val maxBlockSize: Int = 64) extends Module {
  require(sampleBits >= 1, "BlockScheduler sampleBits must be positive")
  require(maxBlockSize >= 1, "BlockScheduler maxBlockSize must be positive")

  private val positionWidth = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockConfig(maxBlockSize)))
    val in  = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new BlockSample(sampleBits))
  })

  val configuredReg = RegInit(false.B)
  val frameOpenReg  = RegInit(false.B)
  val frameIdReg    = RegInit(0.U(16.W))
  val blockSizeReg  = RegInit(0.U(positionWidth.W))
  val positionReg   = RegInit(0.U(positionWidth.W))
  val blockIndexReg = RegInit(0.U(32.W))

  val scheduledBlockEnd = io.in.bits.frameEnd || positionReg === (blockSizeReg - 1.U)

  io.cfg.ready := !configuredReg

  io.out.valid           := configuredReg && io.in.valid
  io.out.bits.sample     := io.in.bits.samples(0)
  io.out.bits.frameId    := frameIdReg
  io.out.bits.blockIndex := blockIndexReg
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.out.bits.blockStart := positionReg === 0.U
  io.out.bits.blockEnd   := scheduledBlockEnd
  io.in.ready            := configuredReg && io.out.ready

  when(io.cfg.fire) {
    assert(io.cfg.bits.blockSize >= 1.U && io.cfg.bits.blockSize <= maxBlockSize.U,
      "BlockScheduler: blockSize is outside the configured implementation limit")

    configuredReg := true.B
    frameOpenReg  := false.B
    frameIdReg    := io.cfg.bits.frameId
    blockSizeReg  := io.cfg.bits.blockSize
    positionReg   := 0.U
    blockIndexReg := 0.U
  }

  when(io.in.fire) {
    assert(io.in.bits.nSamples === 1.U,
      "BlockScheduler: this implementation accepts one sample per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "BlockScheduler: frameStart must mark exactly the first sample")

    frameOpenReg := !io.in.bits.frameEnd

    when(scheduledBlockEnd) {
      positionReg := 0.U
      when(!io.in.bits.frameEnd) {
        blockIndexReg := blockIndexReg + 1.U
      }
    }.otherwise {
      positionReg := positionReg + 1.U
    }

    when(io.in.bits.frameEnd) {
      configuredReg := false.B
      positionReg   := 0.U
      blockIndexReg := 0.U
    }
  }
}
