/*
 * ReMoZ | adapters | ByteUnpacker
 *
 * - Input: in (ByteBeat).
 * - Output: out (ByteBeat).
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.ByteBeat

/**
  * Expands each wide ByteBeat into a scalar byte stream.
  *
  * The input beat is retained until all of its valid low-order lanes have been
  * consumed. Start is attached only to lane zero of a starting beat, and end
  * is attached only to the final valid lane of an ending beat.
  */
class ByteUnpacker(val inBytes: Int = 4) extends Module {
  require(inBytes >= 1, "ByteUnpacker inBytes must be positive")

  private val countWidth = log2Ceil(inBytes + 1)
  private val indexWidth = math.max(1, log2Ceil(inBytes))

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new ByteBeat(1))
  })

  val activeReg = RegInit(false.B)
  val dataReg   = RegInit(0.U((inBytes * 8).W))
  val countReg  = RegInit(0.U(countWidth.W))
  val indexReg  = RegInit(0.U(indexWidth.W))
  val startReg  = RegInit(false.B)
  val endReg    = RegInit(false.B)

  val lanes = Wire(Vec(inBytes, UInt(8.W)))
  for (lane <- 0 until inBytes) {
    lanes(lane) := dataReg(8 * lane + 7, 8 * lane)
  }

  val retiresBeat = activeReg && indexReg === (countReg - 1.U)
  // The final scalar byte and the next wide beat may transfer together. The
  // input load below has priority over retirement so the replacement beat is
  // active on the following cycle without a bubble.
  io.in.ready       := !activeReg || (retiresBeat && io.out.ready)
  io.out.valid      := activeReg
  io.out.bits.data  := lanes(indexReg)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := startReg && indexReg === 0.U
  io.out.bits.frameEnd   := endReg && indexReg === (countReg - 1.U)

  when(io.out.fire) {
    when(retiresBeat) {
      activeReg := false.B
    }.otherwise {
      indexReg := indexReg + 1.U
    }
  }

  // Keep this assignment after retirement: a simultaneous refill owns the
  // state for the next cycle.
  when(io.in.fire) {
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U,
      "ByteUnpacker: nBytes is outside the physical input width")

    activeReg := true.B
    dataReg   := io.in.bits.data
    countReg  := io.in.bits.nBytes
    indexReg  := 0.U
    startReg  := io.in.bits.frameStart
    endReg    := io.in.bits.frameEnd
  }
}
