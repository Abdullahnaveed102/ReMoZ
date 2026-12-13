/*
 * ReMoZ | szp | SzpMagnitudeUnpackerSpec
 *
 * - Invert the two-region layout for widths zero through 32.
 * - Reject a mismatched magnitude byte count.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.SzpSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

/** Recovers every possible uint32 width and rejects inconsistent byte counts. */
class SzpMagnitudeUnpackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpMagnitudeUnpacker"

  it should "invert the two-region layout for widths zero through 32" in {
    (0 to 32).foreach { width =>
      test(new SzpMagnitudeUnpacker(4)) { dut =>
        val mask = if (width == 0) BigInt(0) else (BigInt(1) << width) - 1
        val values = Seq(mask, mask / 3, BigInt(0))
        val bytes = SzpSimpleIntGolden.packMagnitudes(values, width)
        dut.io.in.bits.tag.frameId.poke(4.U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(values.size.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.bitWidth.poke(width.U)
        dut.io.in.bits.signBytes.poke((if (width == 0) 0 else 1).U)
        dut.io.in.bits.signPayload.poke(0.U)
        dut.io.in.bits.magnitudeBytes.poke(bytes.size.U)
        dut.io.in.bits.magnitudePayload.poke(SzpSimpleIntGolden.bytesToBigInt(bytes).U)
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)
        dut.io.out.valid.expect(true.B)
        values.zipWithIndex.foreach { case (value, index) =>
          dut.io.out.bits.magnitudes(index).expect(value.U)
        }
      }
    }
  }

  it should "reject a mismatched magnitude byte count" in {
    test(new SzpMagnitudeUnpacker(4)) { dut =>
      dut.io.in.bits.tag.frameId.poke(4.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(3.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.bitWidth.poke(9.U)
      dut.io.in.bits.signBytes.poke(1.U)
      dut.io.in.bits.signPayload.poke(0.U)
      dut.io.in.bits.magnitudeBytes.poke(1.U)
      dut.io.in.bits.magnitudePayload.poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
    }
  }

  it should "recover every width in the sequential implementation" in {
    test(new SzpMagnitudeUnpackerSequential(64)) { dut =>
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
        val bytes = SzpSimpleIntGolden.packMagnitudes(values, width)

        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.tag.frameId.poke((200 + width).U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(values.size.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.bitWidth.poke(width.U)
        dut.io.in.bits.signBytes.poke((if (width == 0) 0 else 1).U)
        dut.io.in.bits.signPayload.poke(0.U)
        dut.io.in.bits.magnitudeBytes.poke(bytes.size.U)
        dut.io.in.bits.magnitudePayload.poke(
          SzpSimpleIntGolden.bytesToBigInt(bytes).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 400) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 400, s"sequential unpacker timed out at width $width")
        dut.io.out.bits.tag.frameId.expect((200 + width).U)
        values.zipWithIndex.foreach { case (value, index) =>
          dut.io.out.bits.magnitudes(index).expect(value.U)
        }
        dut.clock.step()
      }
    }
  }
}
