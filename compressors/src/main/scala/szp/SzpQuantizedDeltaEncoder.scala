/*
 * ReMoZ | szp | SzpQuantizedDeltaEncoder
 *
 * - Input: in (CodeBeat).
 * - Output: out (CodeBeat).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{CodeBeat, SzpConstants}

/** Forms exact first-order signed deltas over unsigned 31-bit SZp indices. */
class SzpQuantizedDeltaEncoder extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new CodeBeat(1, SzpConstants.QuantizedBits)))
    val out = Decoupled(new CodeBeat(1, SzpConstants.DeltaBits))
  })

  val previousReg  = RegInit(0.U(32.W))
  val frameOpenReg = RegInit(false.B)

  val current  = Cat(0.U(1.W), io.in.bits.codes(0)).asSInt
  val previous = Cat(0.U(1.W), previousReg).asSInt
  val delta    = Mux(io.in.bits.frameStart, current, current - previous)

  io.out.valid           := io.in.valid
  io.out.bits.codes(0)   := delta.asUInt
  io.out.bits.nCodes     := 1.U
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "SzpQuantizedDeltaEncoder: exactly one code is required per beat")
    assert(!io.in.bits.codes(0)(31),
      "SzpQuantizedDeltaEncoder: quantized values must fit signed-positive int32")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "SzpQuantizedDeltaEncoder: frameStart must mark exactly the first code")
    previousReg  := io.in.bits.codes(0)
    frameOpenReg := !io.in.bits.frameEnd
  }
}

object EmitSzpQuantizedDeltaEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpQuantizedDeltaEncoder,
    Array("--target-dir", "build/szp_quantized_delta_encoder")
  )
}
