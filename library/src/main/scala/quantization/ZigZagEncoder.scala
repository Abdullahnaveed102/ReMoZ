/*
 * ReMoZ | quantization | ZigZagEncoder
 *
 * - Input: in (CodeBeat).
 * - Output: out (CodeBeat).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.CodeBeat

/**
  * Maps signed two's-complement codes to unsigned codes using ZigZag order.
  *
  * Small magnitudes of either sign become small unsigned values: 0, -1, 1,
  * -2 map to 0, 1, 2, 3. This makes the following variable-length encoder
  * effective for both positive and negative deltas.
  */
class ZigZagEncoder(val codeBits: Int = 33) extends Module {
  require(codeBits >= 2, "ZigZagEncoder needs at least two code bits")

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new CodeBeat(1, codeBits)))
    val out = Decoupled(new CodeBeat(1, codeBits))
  })

  val value    = io.in.bits.codes(0)
  val shifted  = (value << 1)(codeBits - 1, 0)
  val signMask = Fill(codeBits, value(codeBits - 1))

  io.out.valid           := io.in.valid
  io.out.bits.codes(0)   := shifted ^ signMask
  io.out.bits.nCodes     := io.in.bits.nCodes
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "ZigZagEncoder: this implementation accepts one code per beat")
  }
}
