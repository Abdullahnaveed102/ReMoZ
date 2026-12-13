/*
 * ReMoZ | szp | SzpSignMagnitudeBlockExpanderSpec
 *
 * - Expand only valid lanes under stalls.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies scalar release order and final-frame marker propagation. */
class SzpSignMagnitudeBlockExpanderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpSignMagnitudeBlockExpander"

  it should "expand only valid lanes under stalls" in {
    test(new SzpSignMagnitudeBlockExpander(4)) { dut =>
      dut.io.in.bits.tag.frameId.poke(3.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(3.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.bitWidth.poke(4.U)
      val values = Seq((false, 1), (true, 2), (false, 7))
      (0 until 4).foreach { i =>
        dut.io.in.bits.signs(i).poke((i < 3 && values(i)._1).B)
        dut.io.in.bits.magnitudes(i).poke((if (i < 3) values(i)._2 else 0).U)
      }
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      values.indices.foreach { index =>
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.sign.expect(values(index)._1.B)
        dut.io.out.bits.magnitude.expect(values(index)._2.U)
        dut.io.out.bits.frameEnd.expect((index == values.size - 1).B)
        dut.clock.step(2)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
      dut.io.in.ready.expect(true.B)
    }
  }
}
