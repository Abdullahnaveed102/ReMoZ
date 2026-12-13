/*
 * ReMoZ | adapters | BytePacker
 *
 * Flush a partial beat at the end of a frame.
 * - Input: in (ByteBeat).
 * - Output: out (ByteBeat).
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.ByteBeat

/**
  * Packs a scalar ByteBeat stream into contiguous low-lane wide beats.
  *
  * A full beat is emitted as soon as `outBytes` bytes have arrived. The final
  * frame byte flushes a partial beat, preserving frame markers. The completed
  * output beat is registered and therefore remains stable for arbitrary
  * downstream stalls.
  */
class BytePacker(val outBytes: Int = 4) extends Module {
  require(outBytes >= 1, "BytePacker outBytes must be positive")

  private val countWidth = log2Ceil(outBytes + 1)

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(outBytes))
  })

  val bufferReg     = RegInit(VecInit(Seq.fill(outBytes)(0.U(8.W))))
  val countReg      = RegInit(0.U(countWidth.W))
  val groupStartReg = RegInit(false.B)
  val frameOpenReg  = RegInit(false.B)

  val outValidReg = RegInit(false.B)
  val outReg      = Reg(new ByteBeat(outBytes))

  // The assembly buffer has already been cleared when outValidReg is set.
  // Accept the first byte of the next group while the completed beat retires;
  // this removes the otherwise mandatory empty cycle between adjacent groups.
  io.in.ready  := !outValidReg || io.out.ready
  io.out.valid := outValidReg
  io.out.bits  := outReg

  val pushedBytes = Wire(Vec(outBytes, UInt(8.W)))
  for (lane <- 0 until outBytes) {
    pushedBytes(lane) := Mux(countReg === lane.U, io.in.bits.data(7, 0), bufferReg(lane))
  }

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    val fillsBeat = countReg === (outBytes - 1).U
    val flushes   = fillsBeat || io.in.bits.frameEnd

    assert(io.in.bits.nBytes === 1.U,
      "BytePacker: scalar input must contain exactly one byte")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "BytePacker: frameStart must mark exactly the first byte")

    frameOpenReg := !io.in.bits.frameEnd

    when(countReg === 0.U) {
      groupStartReg := io.in.bits.frameStart
    }

    when(flushes) {
      outReg.data       := pushedBytes.asUInt
      outReg.nBytes     := countReg + 1.U
      outReg.frameStart := Mux(countReg === 0.U, io.in.bits.frameStart, groupStartReg)
      outReg.frameEnd   := io.in.bits.frameEnd
      outValidReg       := true.B
      countReg          := 0.U
      bufferReg         := VecInit(Seq.fill(outBytes)(0.U(8.W)))
    }.otherwise {
      bufferReg(countReg) := io.in.bits.data(7, 0)
      countReg := countReg + 1.U
    }
  }
}
