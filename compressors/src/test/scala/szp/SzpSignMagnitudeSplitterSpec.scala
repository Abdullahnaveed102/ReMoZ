/*
 * ReMoZ | szp | SzpSignMagnitudeSplitterSpec
 *
 * - Produce canonical signs and magnitudes.
 * - Reject magnitude 2^32.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.signedBits
import org.scalatest.flatspec.AnyFlatSpec

/** Checks positive, negative, zero, and unrepresentable delta magnitudes. */
class SzpSignMagnitudeSplitterSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpSignMagnitudeSplitter"

  it should "produce canonical signs and magnitudes" in {
    test(new SzpSignMagnitudeSplitter) { dut =>
      val values = Seq[BigInt](0, 1, -1, BigInt(Int.MaxValue), BigInt(Int.MinValue))
      val expected = Seq((false, BigInt(0)), (false, BigInt(1)), (true, BigInt(1)),
        (false, BigInt(Int.MaxValue)), (true, BigInt(1) << 31))
      dut.io.out.ready.poke(true.B)
      values.indices.foreach { index =>
        dut.io.in.bits.codes(0).poke(signedBits(values(index), 33).U)
        dut.io.in.bits.nCodes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.io.out.bits.sign.expect(expected(index)._1.B)
        dut.io.out.bits.magnitude.expect(expected(index)._2.U)
        dut.clock.step()
      }
    }
  }

  it should "reject magnitude 2^32" in {
    test(new SzpSignMagnitudeSplitter) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.codes(0).poke((BigInt(1) << 32).U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
    }
  }
}
