/*
 * ReMoZ | coding | FixedWidthBlockUnpacker
 *
 * - Input: in (PackedBlock).
 * - Output: out (OffsetBlock).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{OffsetBlock, PackedBlock}

/**
  * Extracts minimum-relative codes from a FixedWidthBlockPacker payload.
  *
  * The inverse recomputes the expected bit and byte counts from itemCount and
  * bitWidth, preventing padding from becoming data. Width zero reconstructs a
  * vector of zero offsets for a constant block.
  */
class FixedWidthBlockUnpacker(val sampleBits: Int = 32, val maxBlockSize: Int = 64) extends Module {
  require(sampleBits >= 1, "FixedWidthBlockUnpacker sampleBits must be positive")
  require(maxBlockSize >= 1, "FixedWidthBlockUnpacker maxBlockSize must be positive")

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new PackedBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new OffsetBlock(maxBlockSize, sampleBits))
  })

  val expectedBits  = io.in.bits.tag.itemCount * io.in.bits.bitWidth
  val expectedBytes = (expectedBits + 7.U) >> 3
  val maskWide      = (1.U((sampleBits + 1).W) << io.in.bits.bitWidth) - 1.U
  val valueMask     = maskWide(sampleBits - 1, 0)

  io.out.valid         := io.in.valid
  io.out.bits.tag      := io.in.bits.tag
  io.out.bits.base     := io.in.bits.base
  io.out.bits.bitWidth := io.in.bits.bitWidth
  io.in.ready          := io.out.ready

  for (index <- 0 until maxBlockSize) {
    val valid = index.U < io.in.bits.tag.itemCount
    val shiftAmount = io.in.bits.bitWidth * index.U
    val shifted = io.in.bits.payload >> shiftAmount
    io.out.bits.offsets(index) := Mux(valid, shifted(sampleBits - 1, 0) & valueMask, 0.U)
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "FixedWidthBlockUnpacker: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "FixedWidthBlockUnpacker: bitWidth exceeds the sample representation")
    assert(io.in.bits.nBits === expectedBits,
      "FixedWidthBlockUnpacker: nBits disagrees with itemCount and bitWidth")
    assert(io.in.bits.nBytes === expectedBytes,
      "FixedWidthBlockUnpacker: nBytes disagrees with the padded payload length")
  }
}
