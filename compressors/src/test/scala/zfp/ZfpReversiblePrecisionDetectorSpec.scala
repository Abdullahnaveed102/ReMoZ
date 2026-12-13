/*
 * ReMoZ | zfp | ZfpReversiblePrecisionDetectorSpec
 *
 * - Match C-derived all-zero, MSB, middle, and LSB vectors.
 * - Match an independent trailing-zero model for random blocks.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ZfpCoefficientGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Checks trailing-zero precision, including its intentionally reversed intuition. */
class ZfpReversiblePrecisionDetectorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpReversiblePrecisionDetector"

  it should "match C-derived all-zero, MSB, middle, and LSB vectors" in {
    test(new ZfpReversiblePrecisionDetector) { dut =>
      val cases = Seq(
        Seq[BigInt](0, 0, 0, 0) -> 1,
        Seq[BigInt](BigInt("80000000", 16), 0, 0, 0) -> 1,
        Seq[BigInt](BigInt("40000000", 16), 0, 0, 0) -> 2,
        Seq[BigInt](BigInt("00010000", 16), 0, 0, 0) -> 16,
        Seq[BigInt](1, 0, 0, 0) -> 32,
        Seq[BigInt](BigInt("80000000", 16), 8, 0, 0) -> 29
      )

      dut.io.out.ready.poke(true.B)
      cases.zipWithIndex.foreach { case ((coefficients, precision), index) =>
        dut.io.in.bits.tag.frameId.poke(74.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(4.U)
        dut.io.in.bits.tag.lastBlock.poke((index == cases.size - 1).B)
        for (lane <- 0 until 4) {
          dut.io.in.bits.coefficients(lane).poke(coefficients(lane).U)
        }
        dut.io.in.valid.poke(true.B)

        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.precision.expect(precision.U)
        for (lane <- 0 until 4) {
          dut.io.out.bits.coefficients(lane).expect(coefficients(lane).U)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }

  it should "match an independent trailing-zero model for random blocks" in {
    test(new ZfpReversiblePrecisionDetector) { dut =>
      val random = new Random(0x2f0c15)
      dut.io.out.ready.poke(true.B)

      for (index <- 0 until 512) {
        val coefficients = Seq.fill(4)(
          BigInt(random.nextInt()) & ZfpCoefficientGolden.Mask32
        )
        val expected = ZfpCoefficientGolden.precision(coefficients)

        dut.io.in.bits.tag.frameId.poke(75.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(((index % 4) + 1).U)
        dut.io.in.bits.tag.lastBlock.poke((index == 511).B)
        for (lane <- 0 until 4) {
          dut.io.in.bits.coefficients(lane).poke(coefficients(lane).U)
        }
        dut.io.in.valid.poke(true.B)

        dut.io.out.bits.precision.expect(expected.U)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
