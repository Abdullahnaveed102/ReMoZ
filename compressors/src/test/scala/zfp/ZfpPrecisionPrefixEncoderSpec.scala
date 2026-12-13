/*
 * ReMoZ | zfp | ZfpPrecisionPrefixEncoderSpec
 *
 * - Encode precision one through 32 as five-bit zero through 31.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks all 32 legal precision-to-prefix mappings. */
class ZfpPrecisionPrefixEncoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpPrecisionPrefixEncoder"

  it should "encode precision one through 32 as five-bit zero through 31" in {
    test(new ZfpPrecisionPrefixEncoder) { dut =>
      dut.io.out.ready.poke(true.B)

      for (precision <- 1 to 32) {
        dut.io.in.bits.tag.frameId.poke(76.U)
        dut.io.in.bits.tag.blockIndex.poke((precision - 1).U)
        dut.io.in.bits.tag.itemCount.poke(((precision - 1) % 4 + 1).U)
        dut.io.in.bits.tag.lastBlock.poke((precision == 32).B)
        for (lane <- 0 until 4) {
          dut.io.in.bits.coefficients(lane).poke((precision * 16 + lane).U)
        }
        dut.io.in.bits.precision.poke(precision.U)
        dut.io.in.valid.poke(true.B)

        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.precisionCode.expect((precision - 1).U)
        for (lane <- 0 until 4) {
          dut.io.out.bits.coefficients(lane).expect((precision * 16 + lane).U)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
