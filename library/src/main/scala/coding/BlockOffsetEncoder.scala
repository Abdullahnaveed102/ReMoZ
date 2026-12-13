/*
 * ReMoZ | coding | BlockOffsetEncoder
 *
 * - Input: in (AnalyzedBlock).
 * - Output: out (OffsetBlock).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{AnalyzedBlock, OffsetBlock}

/**
  * Converts samples to unsigned offsets from the block minimum.
  *
  * Keep normalization separate from bit packing. A predictor or quantizer
  * can use the same packer if it supplies unsigned codes and the width
  * needed to represent them.
  */
class BlockOffsetEncoder(val sampleBits: Int = 32, val maxBlockSize: Int = 64) extends Module {
  require(sampleBits >= 1, "BlockOffsetEncoder sampleBits must be positive")
  require(maxBlockSize >= 1, "BlockOffsetEncoder maxBlockSize must be positive")

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new AnalyzedBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new OffsetBlock(maxBlockSize, sampleBits))
  })

  io.out.valid         := io.in.valid
  io.out.bits.tag      := io.in.bits.tag
  io.out.bits.base     := io.in.bits.min
  io.out.bits.bitWidth := io.in.bits.bitWidth
  io.in.ready          := io.out.ready

  for (index <- 0 until maxBlockSize) {
    val valid = index.U < io.in.bits.tag.itemCount
    val offset = io.in.bits.samples(index) - io.in.bits.min
    io.out.bits.offsets(index) := Mux(valid, offset, 0.U)

    when(io.in.fire && valid) {
      assert(offset <= io.in.bits.range,
        "BlockOffsetEncoder: minimum-relative offset exceeds the analyzed range")
    }
  }

  when(io.in.fire) {
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "BlockOffsetEncoder: bitWidth exceeds the sample representation")
  }
}
