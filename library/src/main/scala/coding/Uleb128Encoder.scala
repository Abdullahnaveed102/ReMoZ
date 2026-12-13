/*
 * ReMoZ | coding | Uleb128Encoder
 *
 * - Input: in (CodeBeat).
 * - Output: out (ByteBeat).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, CodeBeat}

/**
  * Serializes one unsigned code as unsigned LEB128 bytes.
  *
  * Seven payload bits are emitted per byte; bit seven indicates that another
  * byte follows. The module reserves the current code internally, so its input
  * is backpressured until all bytes for that code have been accepted.
  */
class Uleb128Encoder(val codeBits: Int = 33) extends Module {
  require(codeBits >= 7, "Uleb128Encoder codeBits must be at least seven")

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new CodeBeat(1, codeBits)))
    val out = Decoupled(new ByteBeat(1))
  })

  val activeReg    = RegInit(false.B)
  val remainingReg = RegInit(0.U(codeBits.W))
  val startReg     = RegInit(false.B)
  val endReg       = RegInit(false.B)
  val firstByteReg = RegInit(false.B)

  val hasMore = (remainingReg >> 7) =/= 0.U

  io.in.ready           := !activeReg
  io.out.valid          := activeReg
  io.out.bits.data      := Cat(hasMore, remainingReg(6, 0))
  io.out.bits.nBytes    := 1.U
  io.out.bits.frameStart := startReg && firstByteReg
  io.out.bits.frameEnd   := endReg && !hasMore

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "Uleb128Encoder: this implementation accepts one code per beat")

    activeReg    := true.B
    remainingReg := io.in.bits.codes(0)
    startReg     := io.in.bits.frameStart
    endReg       := io.in.bits.frameEnd
    firstByteReg := true.B
  }

  when(io.out.fire) {
    when(hasMore) {
      remainingReg := remainingReg >> 7
      firstByteReg := false.B
    }.otherwise {
      activeReg := false.B
    }
  }
}
