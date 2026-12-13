/*
 * ReMoZ | szp | SzpRationalDequantizer
 *
 * - Inputs: cfg (SzpRationalConfig), in (CodeBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Exact arithmetic inverse-side reconstruction for SzpRationalQuantizer. */
class SzpRationalDequantizer(val sampleBits: Int = 32) extends Module {
  require(Seq(16, 32).contains(sampleBits),
    "SzpRationalDequantizer supports unsigned 16- or 32-bit samples")

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new SzpRationalConfig))
    val in    = Flipped(Decoupled(new CodeBeat(1, SzpConstants.QuantizedBits)))
    val out   = Decoupled(new SampleBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val frameOpenReg  = RegInit(false.B)
  val frameIdReg    = RegInit(0.U(16.W))
  val numerReg      = RegInit(1.U(32.W))
  val denomReg      = RegInit(1.U(32.W))

  val product       = io.in.bits.codes(0) * numerReg
  val reconstructed = product / denomReg
  val maxSample     = ((BigInt(1) << sampleBits) - 1).U
  val overflow      = reconstructed > maxSample

  io.cfg.ready             := !configuredReg
  io.out.valid             := configuredReg && io.in.valid && !overflow
  io.out.bits.samples(0)   := reconstructed(sampleBits - 1, 0)
  io.out.bits.nSamples     := 1.U
  io.out.bits.frameStart   := io.in.bits.frameStart
  io.out.bits.frameEnd     := io.in.bits.frameEnd
  io.in.ready              := configuredReg && Mux(overflow, true.B, io.out.ready)
  io.error.valid           := io.in.fire && overflow
  io.error.bits            := StreamStatus.ArithmeticOverflow

  when(io.cfg.fire) {
    assert(io.cfg.bits.errNumer =/= 0.U && io.cfg.bits.errDenom =/= 0.U,
      "SzpRationalDequantizer: rational error fields must be nonzero")
    configuredReg := true.B
    frameOpenReg  := false.B
    frameIdReg    := io.cfg.bits.frameId
    numerReg      := io.cfg.bits.errNumer
    denomReg      := io.cfg.bits.errDenom
  }

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "SzpRationalDequantizer: exactly one code is required per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "SzpRationalDequantizer: frameStart must mark exactly the first code")

    when(overflow || io.in.bits.frameEnd) {
      configuredReg := false.B
      frameOpenReg  := false.B
      frameIdReg    := 0.U
      numerReg      := 1.U
      denomReg      := 1.U
    }.otherwise {
      frameOpenReg := true.B
    }
  }
}

/** Emits a representative 32-bit rational dequantizer for RTL inspection. */
object EmitSzpRationalDequantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpRationalDequantizer(32),
    Array("--target-dir", "build/szp_rational_dequantizer")
  )
}
