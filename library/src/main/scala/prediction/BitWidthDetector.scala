/*
 * ReMoZ | prediction | BitWidthDetector
 *
 * - Input: in (MinMaxBlock).
 * - Output: out (AnalyzedBlock).
 */

package modularhwcomp.statistics

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{AnalyzedBlock, MinMaxBlock}

/**
  * Computes the unsigned range and minimum fixed width needed for a block.
  *
  * The range calculation is valid for both signed-ordered and unsigned min/max
  * bit patterns. Constant blocks use width zero and therefore require no
  * payload bits; otherwise width is the highest set range bit plus one.
  */
class BitWidthDetector(val sampleBits: Int = 32, val maxBlockSize: Int = 64) extends Module {
  require(sampleBits >= 1, "BitWidthDetector sampleBits must be positive")
  require(maxBlockSize >= 1, "BitWidthDetector maxBlockSize must be positive")

  private val widthBits = log2Ceil(sampleBits + 1)

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new MinMaxBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new AnalyzedBlock(maxBlockSize, sampleBits))
  })

  val range = io.in.bits.max - io.in.bits.min
  val bitWidth = Wire(UInt(widthBits.W))
  bitWidth := 0.U
  for (bit <- 0 until sampleBits) {
    when(range(bit)) {
      bitWidth := (bit + 1).U
    }
  }

  io.out.valid          := io.in.valid
  io.out.bits.tag       := io.in.bits.tag
  io.out.bits.samples   := io.in.bits.samples
  io.out.bits.min       := io.in.bits.min
  io.out.bits.max       := io.in.bits.max
  io.out.bits.range     := range
  io.out.bits.bitWidth  := bitWidth
  io.out.bits.constant  := range === 0.U
  io.in.ready           := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BitWidthDetector: itemCount is outside the bounded block")
  }
}
