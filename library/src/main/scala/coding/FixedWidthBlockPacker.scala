/*
 * ReMoZ | coding | FixedWidthBlockPacker
 *
 * - Input: in (OffsetBlock).
 * - Output: out (PackedBlock).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{OffsetBlock, PackedBlock}

/**
  * Packs minimum-relative codes into one bounded LSB-first block payload.
  *
  * Every valid code uses the block's exact bitWidth. Lane zero occupies the
  * least-significant payload bits, and a constant block produces zero payload
  * bits and bytes. Metadata remains explicit so a serializer can choose any
  * external block layout without changing this arithmetic module.
  */
class FixedWidthBlockPacker(val sampleBits: Int = 32, val maxBlockSize: Int = 64) extends Module {
  require(sampleBits >= 1, "FixedWidthBlockPacker sampleBits must be positive")
  require(maxBlockSize >= 1, "FixedWidthBlockPacker maxBlockSize must be positive")

  private val maxPayloadBits = maxBlockSize * sampleBits

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new OffsetBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new PackedBlock(maxBlockSize, sampleBits))
  })

  val packedTerms = Wire(Vec(maxBlockSize, UInt(maxPayloadBits.W)))
  for (index <- 0 until maxBlockSize) {
    val valid = index.U < io.in.bits.tag.itemCount
    val widened = Wire(UInt(maxPayloadBits.W))
    widened := io.in.bits.offsets(index)
    val shiftAmount = io.in.bits.bitWidth * index.U
    packedTerms(index) := Mux(valid, (widened << shiftAmount)(maxPayloadBits - 1, 0), 0.U)

    when(io.in.fire && valid) {
      assert((io.in.bits.offsets(index) >> io.in.bits.bitWidth) === 0.U,
        "FixedWidthBlockPacker: an offset does not fit the declared bitWidth")
    }
  }

  val packedPayload = packedTerms.reduce(_ | _)
  val nBitsFull     = io.in.bits.tag.itemCount * io.in.bits.bitWidth
  val nBytesFull    = (nBitsFull + 7.U) >> 3

  io.out.valid         := io.in.valid
  io.out.bits.tag      := io.in.bits.tag
  io.out.bits.base     := io.in.bits.base
  io.out.bits.bitWidth := io.in.bits.bitWidth
  io.out.bits.nBits    := nBitsFull
  io.out.bits.nBytes   := nBytesFull
  io.out.bits.payload  := packedPayload
  io.in.ready          := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "FixedWidthBlockPacker: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "FixedWidthBlockPacker: bitWidth exceeds the sample representation")
    assert(nBitsFull <= maxPayloadBits.U,
      "FixedWidthBlockPacker: payload exceeds its elaborated capacity")
  }
}
