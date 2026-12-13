/*
 * ReMoZ | prediction | DeltaDecoder
 *
 * - Input: in (CodeBeat).
 * - Output: out (SampleBeat).
 */

package modularhwcomp.prediction

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{CodeBeat, SampleBeat}

/**
  * Reconstructs signed samples from the DeltaEncoder code stream.
  *
  * A starting code is interpreted as an absolute sign-extended sample. Later
  * codes are added to the previous reconstruction. The range assertion catches
  * malformed streams that would not fit the configured sample width.
  */
class DeltaDecoder(val sampleBits: Int = 32) extends Module {
  require(sampleBits >= 2, "DeltaDecoder needs at least two sample bits")

  val codeBits = sampleBits + 1

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new CodeBeat(1, codeBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
  })

  val previousReg  = RegInit(0.U(sampleBits.W))
  val frameOpenReg = RegInit(false.B)

  val delta            = io.in.bits.codes(0).asSInt
  val previousExtended = Cat(previousReg(sampleBits - 1), previousReg).asSInt
  val reconstructed    = Mux(io.in.bits.frameStart, delta, previousExtended + delta)
  val reconstructedBits = reconstructed.asUInt
  val narrowed          = reconstructedBits(sampleBits - 1, 0)
  val narrowedExtended  = Cat(narrowed(sampleBits - 1), narrowed).asSInt

  io.out.valid             := io.in.valid
  io.out.bits.samples(0)   := narrowed
  io.out.bits.nSamples     := 1.U
  io.out.bits.frameStart   := io.in.bits.frameStart
  io.out.bits.frameEnd     := io.in.bits.frameEnd
  io.in.ready              := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "DeltaDecoder: this implementation accepts one code per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "DeltaDecoder: frameStart must mark exactly the first code")
    assert(reconstructed === narrowedExtended,
      "DeltaDecoder: reconstructed sample exceeds the configured signed width")

    previousReg  := narrowed
    frameOpenReg := !io.in.bits.frameEnd
  }
}
