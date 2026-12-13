/*
 * ReMoZ | coding | BlockOffsetDecoder
 *
 * - Input: in (OffsetBlock).
 * - Output: out (SampleBlock).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{OffsetBlock, SampleBlock}

/**
  * Reconstructs original sample bit patterns from base-relative offsets.
  *
  * Unsigned addition is intentionally performed at the sample width. For
  * signed blocks this modular bit operation exactly reverses the raw minimum
  * subtraction performed by BlockOffsetEncoder.
  */
class BlockOffsetDecoder(val sampleBits: Int = 32, val maxBlockSize: Int = 64) extends Module {
  require(sampleBits >= 1, "BlockOffsetDecoder sampleBits must be positive")
  require(maxBlockSize >= 1, "BlockOffsetDecoder maxBlockSize must be positive")

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new OffsetBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
  })

  io.out.valid    := io.in.valid
  io.out.bits.tag := io.in.bits.tag
  io.in.ready     := io.out.ready

  for (index <- 0 until maxBlockSize) {
    val valid = index.U < io.in.bits.tag.itemCount
    io.out.bits.samples(index) := Mux(valid, io.in.bits.base + io.in.bits.offsets(index), 0.U)
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BlockOffsetDecoder: itemCount is outside the bounded block")
  }
}
