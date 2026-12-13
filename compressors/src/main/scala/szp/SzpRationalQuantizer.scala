/*
 * ReMoZ | szp | SzpRationalQuantizer
 *
 * - Inputs: cfg (SzpRationalConfig), in (SampleBeat).
 * - Outputs: out (CodeBeat), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Quantizes unsigned integer samples with an exact positive rational bound.
  *
  * The operation is `q = floor(sample * errDenom / errNumer)`. Products are
  * widened to 64 bits and valid quantized values are restricted to nonnegative
  * signed-32-bit range because the reference SZp header stores q0 as int32.
  */
class SzpRationalQuantizer(val sampleBits: Int = 32) extends Module {
  require(Seq(16, 32).contains(sampleBits),
    "SzpRationalQuantizer supports unsigned 16- or 32-bit samples")

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new SzpRationalConfig))
    val in    = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out   = Decoupled(new CodeBeat(1, SzpConstants.QuantizedBits))
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val frameOpenReg  = RegInit(false.B)
  val frameIdReg    = RegInit(0.U(16.W))
  val numerReg      = RegInit(1.U(32.W))
  val denomReg      = RegInit(1.U(32.W))

  val product  = io.in.bits.samples(0) * denomReg
  val quotient = product / numerReg
  val overflow = quotient > ((BigInt(1) << 31) - 1).U

  io.cfg.ready           := !configuredReg
  io.out.valid           := configuredReg && io.in.valid && !overflow
  io.out.bits.codes(0)   := quotient(31, 0)
  io.out.bits.nCodes     := 1.U
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := configuredReg && Mux(overflow, true.B, io.out.ready)
  io.error.valid         := io.in.fire && overflow
  io.error.bits          := StreamStatus.ArithmeticOverflow

  when(io.cfg.fire) {
    assert(io.cfg.bits.errNumer =/= 0.U && io.cfg.bits.errDenom =/= 0.U,
      "SzpRationalQuantizer: rational error fields must be nonzero")
    configuredReg := true.B
    frameOpenReg  := false.B
    frameIdReg    := io.cfg.bits.frameId
    numerReg      := io.cfg.bits.errNumer
    denomReg      := io.cfg.bits.errDenom
  }

  when(io.in.fire) {
    assert(io.in.bits.nSamples === 1.U,
      "SzpRationalQuantizer: exactly one sample is required per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "SzpRationalQuantizer: frameStart must mark exactly the first sample")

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

/** Emits a representative 32-bit rational quantizer for RTL inspection. */
object EmitSzpRationalQuantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpRationalQuantizer(32),
    Array("--target-dir", "build/szp_rational_quantizer")
  )
}
