/*
 * ReMoZ | szp | SzpHeaderSerializer
 *
 * - Inputs: cfg (SzpCodecConfig), first (CodeBeat).
 * - Outputs: out (ByteBeat), done (Bool).
 */

package modularhwcomp.formats.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Emits the exact 14-byte project-local SZp integer header.
  *
  * The two inputs may arrive independently. Bytes are element width, one-byte
  * block size, little-endian rational numerator and denominator, then the
  * nonnegative signed-int32 q0. Source count remains external like the C API.
  */
class SzpHeaderSerializer(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new SzpCodecConfig(maxBlockSize)))
    val first = Flipped(Decoupled(new CodeBeat(1, SzpConstants.DeltaBits)))
    val out   = Decoupled(new ByteBeat(1))
    val done  = Output(Bool())
  })

  val cfgReg       = Reg(new SzpCodecConfig(maxBlockSize))
  val firstReg     = RegInit(0.U(32.W))
  val cfgValidReg  = RegInit(false.B)
  val firstValidReg = RegInit(false.B)
  val busyReg      = RegInit(false.B)
  val indexReg     = RegInit(0.U(log2Ceil(SzpConstants.HeaderBytes).W))

  val bytes = Wire(Vec(SzpConstants.HeaderBytes, UInt(8.W)))
  bytes(0) := cfgReg.frame.elementBits
  bytes(1) := cfgReg.blockSize
  for (index <- 0 until 4) {
    bytes(2 + index)  := cfgReg.errNumer(8 * index + 7, 8 * index)
    bytes(6 + index)  := cfgReg.errDenom(8 * index + 7, 8 * index)
    bytes(10 + index) := firstReg(8 * index + 7, 8 * index)
  }

  io.cfg.ready           := !cfgValidReg && !busyReg
  io.first.ready         := !firstValidReg && !busyReg
  io.out.valid           := busyReg
  io.out.bits.data       := bytes(indexReg)
  io.out.bits.nBytes     := 1.U
  io.out.bits.frameStart := indexReg === 0.U
  io.out.bits.frameEnd   := cfgReg.frame.sourceItemCount === 1.U &&
    indexReg === (SzpConstants.HeaderBytes - 1).U
  io.done := io.out.fire && indexReg === (SzpConstants.HeaderBytes - 1).U

  when(io.cfg.fire) {
    cfgReg      := io.cfg.bits
    cfgValidReg := true.B
  }
  when(io.first.fire) {
    assert(io.first.bits.nCodes === 1.U && io.first.bits.frameStart,
      "SzpHeaderSerializer: first input must be the q0 code")
    assert(!io.first.bits.codes(0)(32) && !io.first.bits.codes(0)(31),
      "SzpHeaderSerializer: q0 must be nonnegative signed int32")
    firstReg      := io.first.bits.codes(0)(31, 0)
    firstValidReg := true.B
  }

  when(!busyReg && cfgValidReg && firstValidReg) {
    busyReg  := true.B
    indexReg := 0.U
  }

  when(io.out.fire) {
    when(indexReg === (SzpConstants.HeaderBytes - 1).U) {
      busyReg       := false.B
      cfgValidReg   := false.B
      firstValidReg := false.B
      indexReg      := 0.U
    }.otherwise {
      indexReg := indexReg + 1.U
    }
  }
}

object EmitSzpHeaderSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpHeaderSerializer(64),
    Array("--target-dir", "build/szp_header_serializer")
  )
}
