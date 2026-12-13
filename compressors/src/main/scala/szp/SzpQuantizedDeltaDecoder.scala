/*
 * ReMoZ | szp | SzpQuantizedDeltaDecoder
 *
 * - Input: in (CodeBeat).
 * - Outputs: out (CodeBeat), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{CodeBeat, StreamStatus, SzpConstants}

/** Reconstructs unsigned SZp quantized values and rejects signed-range overflow. */
class SzpQuantizedDeltaDecoder extends Module {
  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new CodeBeat(1, SzpConstants.DeltaBits)))
    val out   = Decoupled(new CodeBeat(1, SzpConstants.QuantizedBits))
    val error = Valid(StreamStatus())
  })

  val previousReg  = RegInit(0.U(32.W))
  val frameOpenReg = RegInit(false.B)

  val delta         = Cat(io.in.bits.codes(0)(32), io.in.bits.codes(0)).asSInt
  val previous      = Cat(0.U(2.W), previousReg).asSInt
  val reconstructed = Mux(io.in.bits.frameStart, delta, previous + delta)
  val negative      = reconstructed < 0.S
  val overflow      = reconstructed.asUInt > ((BigInt(1) << 31) - 1).U
  val invalid       = negative || overflow

  io.out.valid           := io.in.valid && !invalid
  io.out.bits.codes(0)   := reconstructed.asUInt(31, 0)
  io.out.bits.nCodes     := 1.U
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := Mux(invalid, true.B, io.out.ready)
  io.error.valid         := io.in.fire && invalid
  io.error.bits          := StreamStatus.ArithmeticOverflow

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "SzpQuantizedDeltaDecoder: exactly one code is required per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "SzpQuantizedDeltaDecoder: frameStart must mark exactly the first code")

    when(invalid) {
      previousReg  := 0.U
      frameOpenReg := false.B
    }.otherwise {
      previousReg  := reconstructed.asUInt(31, 0)
      frameOpenReg := !io.in.bits.frameEnd
    }
  }
}

object EmitSzpQuantizedDeltaDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpQuantizedDeltaDecoder,
    Array("--target-dir", "build/szp_quantized_delta_decoder")
  )
}
