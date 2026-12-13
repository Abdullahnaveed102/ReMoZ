/*
 * ReMoZ | quantization | ZigZagDecoder
 *
 * - Input: in (CodeBeat).
 * - Output: out (CodeBeat).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.CodeBeat

/**
  * Inverts the ZigZag mapping back to signed two's-complement codes.
  *
  * The least-significant input bit selects the sign mask while the remaining
  * bits provide the magnitude. The operation is purely combinational and
  * preserves the Decoupled handshake and frame markers.
  */
class ZigZagDecoder(val codeBits: Int = 33) extends Module {
  require(codeBits >= 2, "ZigZagDecoder needs at least two code bits")

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new CodeBeat(1, codeBits)))
    val out = Decoupled(new CodeBeat(1, codeBits))
  })

  val value    = io.in.bits.codes(0)
  val signMask = Fill(codeBits, value(0))

  io.out.valid           := io.in.valid
  io.out.bits.codes(0)   := (value >> 1) ^ signMask
  io.out.bits.nCodes     := io.in.bits.nCodes
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "ZigZagDecoder: this implementation accepts one code per beat")
  }
}
