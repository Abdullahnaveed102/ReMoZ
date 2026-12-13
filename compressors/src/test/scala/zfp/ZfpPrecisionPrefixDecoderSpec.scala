/*
 * ReMoZ | zfp | ZfpPrecisionPrefixDecoderSpec
 *
 * - Decode prefix zero through 31 as precision one through 32.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks all five-bit prefix values to decoded precision 1..32. */
class ZfpPrecisionPrefixDecoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpPrecisionPrefixDecoder"

  it should "decode prefix zero through 31 as precision one through 32" in {
    test(new ZfpPrecisionPrefixDecoder) { dut =>
      dut.io.out.ready.poke(true.B)

      for (code <- 0 until 32) {
        dut.io.in.bits.tag.frameId.poke(77.U)
        dut.io.in.bits.tag.blockIndex.poke(code.U)
        dut.io.in.bits.tag.itemCount.poke((code % 4 + 1).U)
        dut.io.in.bits.tag.lastBlock.poke((code == 31).B)
        for (lane <- 0 until 4) {
          dut.io.in.bits.coefficients(lane).poke((code * 16 + lane).U)
        }
        dut.io.in.bits.precisionCode.poke(code.U)
        dut.io.in.valid.poke(true.B)

        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.precision.expect((code + 1).U)
        for (lane <- 0 until 4) {
          dut.io.out.bits.coefficients(lane).expect((code * 16 + lane).U)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
