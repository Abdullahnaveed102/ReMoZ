/*
 * ReMoZ | szp | SzpSignMagnitudeJoiner
 *
 * - Input: in (SzpSignMagnitudeBeat).
 * - Outputs: out (CodeBeat), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Exact elastic inverse of the SZp sign/magnitude splitter.
  *
  * A one-entry output register makes input readiness independent of the sign
  * and magnitude payload. Noncanonical negative zero is still consumed and
  * reported without producing a code beat; valid results remain stable under
  * arbitrary downstream stalls and the module retains an initiation interval
  * of one cycle while the output advances.
  */
class SzpSignMagnitudeJoiner extends Module {
  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new SzpSignMagnitudeBeat))
    val out   = Decoupled(new CodeBeat(1, SzpConstants.DeltaBits))
    val error = Valid(StreamStatus())
  })

  val nonCanonicalZero = io.in.bits.sign && io.in.bits.magnitude === 0.U
  val positive = Cat(0.U(1.W), io.in.bits.magnitude)
  val signedValue =
    Mux(io.in.bits.sign, (~positive).asUInt +% 1.U, positive)
  val resultValidReg = RegInit(false.B)
  val resultReg = Reg(new CodeBeat(1, SzpConstants.DeltaBits))
  val advance = !resultValidReg || io.out.ready

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg
  when(advance) {
    resultValidReg := io.in.valid && !nonCanonicalZero
    when(io.in.valid && !nonCanonicalZero) {
      resultReg.codes(0) := signedValue
      resultReg.nCodes := 1.U
      resultReg.frameStart := io.in.bits.frameStart
      resultReg.frameEnd := io.in.bits.frameEnd
    }
  }

  io.error.valid := io.in.fire && nonCanonicalZero
  io.error.bits := StreamStatus.MalformedStream
}

object EmitSzpSignMagnitudeJoiner extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignMagnitudeJoiner,
    Array("--target-dir", "build/szp_sign_magnitude_joiner")
  )
}
