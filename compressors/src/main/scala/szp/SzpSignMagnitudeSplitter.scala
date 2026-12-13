/*
 * ReMoZ | szp | SzpSignMagnitudeSplitter
 *
 * - Input: in (CodeBeat).
 * - Outputs: out (SzpSignMagnitudeBeat), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Converts a 33-bit signed SZp delta into canonical sign and uint32 magnitude. */
class SzpSignMagnitudeSplitter extends Module {
  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new CodeBeat(1, SzpConstants.DeltaBits)))
    val out   = Decoupled(new SzpSignMagnitudeBeat)
    val error = Valid(StreamStatus())
  })

  val raw      = io.in.bits.codes(0)
  val negative = raw(32)
  val absolute = Mux(negative, (~raw).asUInt + 1.U, raw)
  val overflow = absolute(32)

  io.out.valid           := io.in.valid && !overflow
  io.out.bits.sign       := negative && absolute.orR
  io.out.bits.magnitude  := absolute(31, 0)
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := Mux(overflow, true.B, io.out.ready)
  io.error.valid         := io.in.fire && overflow
  io.error.bits          := StreamStatus.ArithmeticOverflow

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "SzpSignMagnitudeSplitter: exactly one delta is required per beat")
  }
}

object EmitSzpSignMagnitudeSplitter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignMagnitudeSplitter,
    Array("--target-dir", "build/szp_sign_magnitude_splitter")
  )
}
