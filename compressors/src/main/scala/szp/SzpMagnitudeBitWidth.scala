/*
 * ReMoZ | szp | SzpMagnitudeBitWidth
 *
 * - Input: in (SzpSignMagnitudeBlock).
 * - Output: out (SzpAnalyzedBlock).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Finds the maximum SZp delta magnitude and its exact zero-to-32 bit width. */
class SzpMagnitudeBitWidth(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1)

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SzpSignMagnitudeBlock(maxBlockSize)))
    val out = Decoupled(new SzpAnalyzedBlock(maxBlockSize))
  })

  val maximum = (1 until maxBlockSize).foldLeft(io.in.bits.magnitudes(0)) {
    (current, index) => Mux(index.U < io.in.bits.tag.itemCount &&
      io.in.bits.magnitudes(index) > current, io.in.bits.magnitudes(index), current)
  }
  val detectedWidth = WireDefault(0.U(6.W))
  for (bit <- 0 until 32) {
    when(maximum(bit)) { detectedWidth := (bit + 1).U }
  }

  io.out.valid         := io.in.valid
  io.in.ready          := io.out.ready
  io.out.bits.tag      := io.in.bits.tag
  io.out.bits.bitWidth := detectedWidth
  for (index <- 0 until maxBlockSize) {
    val valid = index.U < io.in.bits.tag.itemCount
    io.out.bits.signs(index) := Mux(valid, io.in.bits.signs(index), false.B)
    io.out.bits.magnitudes(index) := Mux(valid, io.in.bits.magnitudes(index), 0.U)
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SzpMagnitudeBitWidth: itemCount is outside the bounded block")
    for (index <- 0 until maxBlockSize) {
      when(index.U < io.in.bits.tag.itemCount) {
        assert(!(io.in.bits.signs(index) && io.in.bits.magnitudes(index) === 0.U),
          "SzpMagnitudeBitWidth: negative zero is noncanonical")
      }
    }
  }
}

object EmitSzpMagnitudeBitWidth extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpMagnitudeBitWidth(64),
    Array("--target-dir", "build/szp_magnitude_bit_width")
  )
}
