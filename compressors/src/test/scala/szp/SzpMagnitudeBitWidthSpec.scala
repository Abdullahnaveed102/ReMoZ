/*
 * ReMoZ | szp | SzpMagnitudeBitWidthSpec
 *
 * - Detect the exact maximum magnitude width.
 * - Preserve every boundary in the sequential implementation.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Covers zero, byte-boundary, and full uint32 magnitude widths. */
class SzpMagnitudeBitWidthSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpMagnitudeBitWidth"

  it should "detect the exact maximum magnitude width" in {
    Seq(BigInt(0) -> 0, BigInt(1) -> 1, BigInt(255) -> 8,
      BigInt(256) -> 9, BigInt("ffffffff", 16) -> 32).foreach { case (maximum, width) =>
      test(new SzpMagnitudeBitWidth(4)) { dut =>
        dut.io.in.bits.tag.frameId.poke(1.U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(3.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        val values = Seq(BigInt(0), maximum, maximum / 2)
        (0 until 4).foreach { i =>
          dut.io.in.bits.signs(i).poke(false.B)
          dut.io.in.bits.magnitudes(i).poke(
            (if (i < 3) values(i) else BigInt(0)).U)
        }
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)
        dut.io.out.bits.bitWidth.expect(width.U)
      }
    }
  }

  it should "preserve every boundary in the sequential implementation" in {
    test(new SzpMagnitudeBitWidthSequential(64)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      Seq(BigInt(0) -> 0, BigInt(1) -> 1, BigInt(255) -> 8,
        BigInt(256) -> 9, BigInt("ffffffff", 16) -> 32).foreach {
        case (maximum, width) =>
          dut.io.in.ready.expect(true.B)
          dut.io.in.bits.tag.frameId.poke((40 + width).U)
          dut.io.in.bits.tag.blockIndex.poke(0.U)
          dut.io.in.bits.tag.itemCount.poke(64.U)
          dut.io.in.bits.tag.lastBlock.poke(true.B)
          val values = Seq.fill(64)(maximum)
          (0 until 64).foreach { index =>
            dut.io.in.bits.signs(index).poke(false.B)
            dut.io.in.bits.magnitudes(index).poke(
              values(index).U)
          }
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)
          var cycles = 0
          while (!dut.io.out.valid.peek().litToBoolean && cycles < 80) {
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 80, s"sequential width detector timed out at $width")
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.bitWidth.expect(width.U)
          dut.io.out.bits.tag.frameId.expect((40 + width).U)
          dut.clock.step()
      }
    }
  }
}
