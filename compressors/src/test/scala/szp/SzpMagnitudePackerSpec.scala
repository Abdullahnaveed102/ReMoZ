/*
 * ReMoZ | szp | SzpMagnitudePackerSpec
 *
 * - Match the two-region software layout for widths zero through 32.
 * - Preserve the exact layout in the sequential implementation.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.SzpSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

/** Compares every possible magnitude width against an independent C-layout model. */
class SzpMagnitudePackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpMagnitudePacker"

  it should "match the two-region software layout for widths zero through 32" in {
    (0 to 32).foreach { width =>
      test(new SzpMagnitudePacker(4)) { dut =>
        val mask = if (width == 0) BigInt(0) else (BigInt(1) << width) - 1
        val values = Seq(mask, mask / 3, BigInt(0))
        val expected = SzpSimpleIntGolden.packMagnitudes(values, width)
        dut.io.in.bits.tag.frameId.poke(4.U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(values.size.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.bitWidth.poke(width.U)
        dut.io.in.bits.signBytes.poke((if (width == 0) 0 else 1).U)
        dut.io.in.bits.signPayload.poke(0.U)
        (0 until 4).foreach(i =>
          dut.io.in.bits.magnitudes(i).poke(
            (if (i < values.size) values(i) else BigInt(0)).U))
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)
        dut.io.out.bits.magnitudeBytes.expect(expected.size.U)
        dut.io.out.bits.magnitudePayload.expect(SzpSimpleIntGolden.bytesToBigInt(expected).U)
      }
    }
  }

  it should "preserve the exact layout in the sequential implementation" in {
    test(new SzpMagnitudePackerSequential(64)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      (0 to 32).foreach { width =>
        val mask =
          if (width == 0) BigInt(0) else (BigInt(1) << width) - 1
        val values = Seq.tabulate(64) { index =>
          if (index % 3 == 0) mask
          else if (index % 3 == 1) mask / 3 else BigInt(0)
        }
        val expected = SzpSimpleIntGolden.packMagnitudes(values, width)

        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.tag.frameId.poke((100 + width).U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(values.size.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.bitWidth.poke(width.U)
        dut.io.in.bits.signBytes.poke((if (width == 0) 0 else 1).U)
        dut.io.in.bits.signPayload.poke(0.U)
        (0 until 64).foreach(i =>
          dut.io.in.bits.magnitudes(i).poke(
            (if (i < values.size) values(i) else BigInt(0)).U))
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 700) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 700, s"sequential packer timed out at width $width")
        dut.io.out.bits.tag.frameId.expect((100 + width).U)
        dut.io.out.bits.magnitudeBytes.expect(expected.size.U)
        dut.io.out.bits.magnitudePayload.expect(
          SzpSimpleIntGolden.bytesToBigInt(expected).U)
        dut.clock.step()
      }
    }
  }
}
