/*
 * ReMoZ | szp | SzpSignMagnitudeBlockExpanderShiftSpec
 *
 * - Expand partial and full blocks exactly under backpressure.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * Checks shift-order semantics, full-capacity bounds, and output stability.
  *
  * These cases deliberately stall the scalar output so the physical
  * optimization is verified against the same Decoupled contract as the
  * indexed reference implementation.
  */
class SzpSignMagnitudeBlockExpanderShiftSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "SzpSignMagnitudeBlockExpanderShift"

  it should "expand partial and full blocks exactly under backpressure" in {
    test(new SzpSignMagnitudeBlockExpanderShift(64)) { dut =>
      val random = new Random(0x534d4558L)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      Seq(3, 64, 1).zipWithIndex.foreach { case (count, blockIndex) =>
        val values = (0 until count).map { index =>
          val sign = ((index * 7 + blockIndex) & 1) != 0
          val magnitude =
            (BigInt(index + 1) * BigInt("1020304", 16) +
              BigInt(blockIndex)) & BigInt("ffffffff", 16)
          (sign, magnitude)
        }
        val lastBlock = blockIndex == 2

        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.tag.frameId.poke(91.U)
        dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
        dut.io.in.bits.tag.itemCount.poke(count.U)
        dut.io.in.bits.tag.lastBlock.poke(lastBlock.B)
        dut.io.in.bits.bitWidth.poke(32.U)
        (0 until 64).foreach { index =>
          val valid = index < count
          dut.io.in.bits.signs(index).poke(
            (valid && values(index)._1).B)
          dut.io.in.bits.magnitudes(index).poke(
            (if (valid) values(index)._2 else BigInt(0)).U)
        }
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.in.ready.expect(false.B)

        var emitted = 0
        var cycles = 0
        while (emitted < count && cycles < count * 8 + 20) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.sign.expect(values(emitted)._1.B)
          dut.io.out.bits.magnitude.expect(values(emitted)._2.U)
          dut.io.out.bits.frameStart.expect(false.B)
          dut.io.out.bits.frameEnd.expect(
            (lastBlock && emitted == count - 1).B)

          val ready = random.nextBoolean()
          dut.io.out.ready.poke(ready.B)
          dut.clock.step()
          if (ready) {
            emitted += 1
          }
          cycles += 1
        }
        assert(emitted == count, s"block $blockIndex did not drain")
        dut.io.out.valid.expect(false.B)
        dut.io.in.ready.expect(true.B)
      }
    }
  }
}
