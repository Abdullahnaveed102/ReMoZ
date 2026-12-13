/*
 * ReMoZ | prediction | BlockMinMax
 *
 * - Input: in (SampleBlock).
 * - Output: out (MinMaxBlock).
 */

package modularhwcomp.statistics

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{MinMaxBlock, SampleBlock}

/**
  * Computes exact minimum and maximum values for one complete sample block.
  *
  * Signedness is an elaboration parameter so the comparison logic is explicit
  * and cannot silently change with data bits. Invalid lanes beyond itemCount
  * are ignored, which is essential for a short final block.
  */
class BlockMinMax(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val signedData: Boolean = true
) extends Module {
  require(sampleBits >= 1, "BlockMinMax sampleBits must be positive")
  require(maxBlockSize >= 1, "BlockMinMax maxBlockSize must be positive")

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new MinMaxBlock(maxBlockSize, sampleBits))
  })

  private def less(left: UInt, right: UInt): Bool = {
    if (signedData) left.asSInt < right.asSInt else left < right
  }

  private def greater(left: UInt, right: UInt): Bool = {
    if (signedData) left.asSInt > right.asSInt else left > right
  }

  var minValue: UInt = io.in.bits.samples(0)
  var maxValue: UInt = io.in.bits.samples(0)
  for (index <- 1 until maxBlockSize) {
    val valid = index.U < io.in.bits.tag.itemCount
    val value = io.in.bits.samples(index)
    minValue = Mux(valid && less(value, minValue), value, minValue)
    maxValue = Mux(valid && greater(value, maxValue), value, maxValue)
  }

  io.out.valid        := io.in.valid
  io.out.bits.tag     := io.in.bits.tag
  io.out.bits.samples := io.in.bits.samples
  io.out.bits.min     := minValue
  io.out.bits.max     := maxValue
  io.in.ready         := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BlockMinMax: itemCount is outside the bounded block")
  }
}
