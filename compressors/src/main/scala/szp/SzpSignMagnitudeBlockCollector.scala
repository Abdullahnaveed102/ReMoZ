/*
 * ReMoZ | szp | SzpSignMagnitudeBlockCollector
 *
 * - Inputs: cfg (SzpBlockConfig), in (SzpSignMagnitudeBeat).
 * - Output: out (SzpSignMagnitudeBlock).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Collects the post-q0 SZp sign/magnitude stream into runtime-sized blocks.
  *
  * Block boundaries are derived from the configured size and the source-frame
  * end marker; no padding lane becomes semantically valid. One complete block
  * is held until its consumer accepts it.
  */
class SzpSignMagnitudeBlockCollector(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val countBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpBlockConfig(maxBlockSize)))
    val in  = Flipped(Decoupled(new SzpSignMagnitudeBeat))
    val out = Decoupled(new SzpSignMagnitudeBlock(maxBlockSize))
  })

  val configuredReg = RegInit(false.B)
  val frameIdReg    = RegInit(0.U(16.W))
  val blockSizeReg  = RegInit(0.U(countBits.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val countReg      = RegInit(0.U(countBits.W))
  val signsReg      = Reg(Vec(maxBlockSize, Bool()))
  val magnitudesReg = Reg(Vec(maxBlockSize, UInt(32.W)))
  val outReg        = Reg(new SzpSignMagnitudeBlock(maxBlockSize))
  val outValidReg   = RegInit(false.B)

  io.cfg.ready := !configuredReg && !outValidReg
  io.in.ready  := configuredReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits  := outReg

  when(io.cfg.fire) {
    assert(io.cfg.bits.blockSize >= 1.U && io.cfg.bits.blockSize <= maxBlockSize.U,
      "SzpSignMagnitudeBlockCollector: blockSize is outside the bound")
    configuredReg := true.B
    frameIdReg    := io.cfg.bits.frameId
    blockSizeReg  := io.cfg.bits.blockSize
    blockIndexReg := 0.U
    countReg      := 0.U
  }

  when(io.out.fire) {
    outValidReg := false.B
    countReg    := 0.U
    when(outReg.tag.lastBlock) {
      configuredReg := false.B
      frameIdReg    := 0.U
      blockSizeReg  := 0.U
      blockIndexReg := 0.U
    }.otherwise {
      blockIndexReg := blockIndexReg + 1.U
    }
  }

  when(io.in.fire) {
    val nextCount = countReg + 1.U
    val closesBlock = nextCount === blockSizeReg || io.in.bits.frameEnd

    assert(!io.in.bits.frameStart,
      "SzpSignMagnitudeBlockCollector: q0 is external, so body deltas cannot start the frame")
    assert(!(io.in.bits.sign && io.in.bits.magnitude === 0.U),
      "SzpSignMagnitudeBlockCollector: negative zero is noncanonical")
    assert(nextCount <= blockSizeReg,
      "SzpSignMagnitudeBlockCollector: block exceeded its configured size")

    signsReg(countReg)      := io.in.bits.sign
    magnitudesReg(countReg) := io.in.bits.magnitude

    when(closesBlock) {
      outReg.tag.frameId    := frameIdReg
      outReg.tag.blockIndex := blockIndexReg
      outReg.tag.itemCount  := nextCount
      outReg.tag.lastBlock  := io.in.bits.frameEnd
      for (index <- 0 until maxBlockSize) {
        val currentLane = index.U === countReg
        val validLane   = index.U < nextCount
        outReg.signs(index) := Mux(validLane,
          Mux(currentLane, io.in.bits.sign, signsReg(index)), false.B)
        outReg.magnitudes(index) := Mux(validLane,
          Mux(currentLane, io.in.bits.magnitude, magnitudesReg(index)), 0.U)
      }
      outValidReg := true.B
    }.otherwise {
      countReg := nextCount
    }
  }
}

object EmitSzpSignMagnitudeBlockCollector extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignMagnitudeBlockCollector(64),
    Array("--target-dir", "build/szp_sign_magnitude_block_collector")
  )
}
