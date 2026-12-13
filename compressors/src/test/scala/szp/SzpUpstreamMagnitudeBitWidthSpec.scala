/*
 * ReMoZ | szp | SzpUpstreamMagnitudeBitWidthSpec
 *
 * - Match ordinary and power-boundary upstream widths.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Regression checks for upstream SZp's observable `log2f` width boundaries. */
class SzpUpstreamMagnitudeBitWidthSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpUpstreamMagnitudeBitWidthSequential"

  private def check(magnitude: BigInt, expectedWidth: Int): Unit = {
    test(new SzpUpstreamMagnitudeBitWidthSequential(1)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.in.bits.tag.frameId.poke(1.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(1.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.signs(0).poke(false.B)
      dut.io.in.bits.magnitudes(0).poke(magnitude.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.bitWidth.expect(expectedWidth.U)
      dut.clock.step(2)
      dut.io.out.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "match ordinary and power-boundary upstream widths" in {
    check(199998, 18)
    check((BigInt(1) << 25) - 2, 25)
    check((BigInt(1) << 25) - 1, 26)
    check((BigInt(1) << 26) - 3, 26)
    check((BigInt(1) << 26) - 2, 27)
  }
}
