/*
 * ReMoZ | prediction | BitWidthDetectorSpec
 *
 * - Return the exact highest-set-bit width for each block range.
 */

package modularhwcomp.statistics

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks constant, byte-sized, and full-width ranges including signed bit patterns. */
class BitWidthDetectorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BitWidthDetector"

  it should "return the exact highest-set-bit width for each block range" in {
    test(new BitWidthDetector(sampleBits = 32, maxBlockSize = 4)) { dut =>
      val cases = Seq(
        (BigInt(5), BigInt(5), BigInt(0), 0, true),
        (BigInt(10), BigInt(11), BigInt(1), 1, false),
        (BigInt(0), BigInt(255), BigInt(255), 8, false),
        (BigInt("80000000", 16), BigInt("7fffffff", 16), BigInt("ffffffff", 16), 32, false)
      )

      dut.io.out.ready.poke(true.B)
      cases.zipWithIndex.foreach { case ((min, max, range, width, constant), index) =>
        dut.io.in.bits.tag.frameId.poke(7.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(4.U)
        dut.io.in.bits.tag.lastBlock.poke((index == cases.size - 1).B)
        for (lane <- 0 until 4) dut.io.in.bits.samples(lane).poke(0.U)
        dut.io.in.bits.min.poke(min.U)
        dut.io.in.bits.max.poke(max.U)
        dut.io.in.valid.poke(true.B)

        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.range.expect(range.U)
        dut.io.out.bits.bitWidth.expect(width.U)
        dut.io.out.bits.constant.expect(constant.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
