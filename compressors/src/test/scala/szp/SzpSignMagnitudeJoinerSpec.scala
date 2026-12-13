/*
 * ReMoZ | szp | SzpSignMagnitudeJoinerSpec
 *
 * - Restore positive and negative deltas.
 * - Reject noncanonical negative zero.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.signedBits
import org.scalatest.flatspec.AnyFlatSpec

/** Checks exact sign restoration and rejection of negative zero. */
class SzpSignMagnitudeJoinerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpSignMagnitudeJoiner"

  it should "restore positive and negative deltas" in {
    test(new SzpSignMagnitudeJoiner) { dut =>
      val inputs = Seq((false, BigInt(0)), (false, BigInt(17)), (true, BigInt(17)),
        (true, BigInt(1) << 31))
      val expected = Seq[BigInt](0, 17, -17, BigInt(Int.MinValue))
      dut.io.out.ready.poke(true.B)
      inputs.indices.foreach { index =>
        dut.io.in.bits.sign.poke(inputs(index)._1.B)
        dut.io.in.bits.magnitude.poke(inputs(index)._2.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == inputs.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.codes(0).expect(signedBits(expected(index), 33).U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index == inputs.size - 1).B)
        dut.clock.step()
      }
    }
  }

  it should "reject noncanonical negative zero" in {
    test(new SzpSignMagnitudeJoiner) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.sign.poke(true.B)
      dut.io.in.bits.magnitude.poke(0.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
    }
  }
}
