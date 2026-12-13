/*
 * ReMoZ | prediction | DeltaEncoder
 *
 * - Input: in (SampleBeat).
 * - Output: out (CodeBeat).
 */

package modularhwcomp.prediction

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{CodeBeat, SampleBeat}

/**
  * Converts a signed sample stream into first-order deltas.
  *
  * The first code in each frame is the sign-extended absolute sample. Later
  * codes are `current - previous`. One extra code bit preserves the full delta
  * range between the minimum and maximum signed input values. A one-entry
  * registered output isolates the subtractor from the external interface while
  * retaining one-sample-per-cycle throughput under a ready consumer.
  */
class DeltaEncoder(val sampleBits: Int = 32) extends Module {
  require(sampleBits >= 2, "DeltaEncoder needs at least two sample bits")

  val codeBits = sampleBits + 1

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new CodeBeat(1, codeBits))
  })

  val previousReg  = RegInit(0.U(sampleBits.W))
  val frameOpenReg = RegInit(false.B)
  val outValidReg  = RegInit(false.B)
  val outBitsReg   = Reg(new CodeBeat(1, codeBits))

  val currentExtended  = Cat(io.in.bits.samples(0)(sampleBits - 1), io.in.bits.samples(0)).asSInt
  val previousExtended = Cat(previousReg(sampleBits - 1), previousReg).asSInt
  val delta = Mux(io.in.bits.frameStart, currentExtended, currentExtended - previousExtended)

  io.out.valid := outValidReg
  io.out.bits  := outBitsReg
  io.in.ready  := !outValidReg || io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.nSamples === 1.U,
      "DeltaEncoder: this implementation accepts one sample per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "DeltaEncoder: frameStart must mark exactly the first sample")

    previousReg  := io.in.bits.samples(0)
    frameOpenReg := !io.in.bits.frameEnd

    outBitsReg.codes(0)   := delta.asUInt
    outBitsReg.nCodes     := 1.U
    outBitsReg.frameStart := io.in.bits.frameStart
    outBitsReg.frameEnd   := io.in.bits.frameEnd
    outValidReg           := true.B
  }.elsewhen(io.out.fire) {
    outValidReg := false.B
  }
}
