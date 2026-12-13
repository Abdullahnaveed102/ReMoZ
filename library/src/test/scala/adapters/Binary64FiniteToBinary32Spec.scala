/*
 * ReMoZ | adapters | Binary64FiniteToBinary32Spec
 *
 * - Match host nearest-even narrowing for finite values.
 * - Reject nonfinite input and finite-to-infinity overflow.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class Binary64FiniteToBinary32Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary64FiniteToBinary32Rne"

  private val mask64 = (BigInt(1) << 64) - 1

  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & mask64

  private def expected(value: Double): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value.toFloat)) & 0xffffffffL

  it should "match host nearest-even narrowing for finite values" in {
    test(new Binary64FiniteToBinary32Rne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      val directed = Vector(
        0.0, -0.0, 1.0, -1.0,
        java.lang.Float.MIN_VALUE.toDouble,
        java.lang.Float.MIN_NORMAL.toDouble,
        Math.scalb(1.0, -150),
        Math.nextDown(Math.scalb(1.0, -150)),
        Math.nextUp(Math.scalb(1.0, -150)),
        java.lang.Float.MIN_NORMAL.toDouble - Math.scalb(1.0, -150),
        java.lang.Float.MAX_VALUE.toDouble,
        Math.nextDown(java.lang.Float.MAX_VALUE.toDouble),
        1.0000000596046448,
        -1.0000000596046448)
      val random = new Random(0x53504552524cL)
      val randomFinite = Vector.fill(2000) {
        var raw = random.nextLong()
        while (((raw >>> 52) & 0x7ffL) == 0x7ffL) raw = random.nextLong()
        java.lang.Double.longBitsToDouble(raw)
      }.filter(value => java.lang.Float.isFinite(value.toFloat))

      (directed ++ randomFinite).foreach { value =>
        dut.io.in.bits.storedBits.poke(bits(value).U)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        var waited = 0
        while (!dut.io.out.valid.peek().litToBoolean && waited < 64) {
          dut.clock.step()
          waited += 1
        }
        assert(waited < 64, "iterative narrowing did not produce a result")
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.storedBits.expect(expected(value).U)
      }
    }
  }

  it should "reject nonfinite input and finite-to-infinity overflow" in {
    test(new Binary64FiniteToBinary32Rne) { dut =>
      dut.io.out.ready.poke(true.B)
      val rejected = Vector(
        bits(Double.PositiveInfinity),
        bits(Double.NegativeInfinity),
        BigInt("7ff8000000000001", 16),
        bits(java.lang.Float.MAX_VALUE.toDouble * 2.0))
      rejected.foreach { word =>
        dut.io.in.bits.storedBits.poke(word.U)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.isValid.expect(false.B)
        dut.io.out.bits.storedBits.expect(0.U)
      }
    }
  }

  it should "hold a pending result stable under backpressure" in {
    test(new Binary64FiniteToBinary32Rne) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.storedBits.poke(bits(-3.25).U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      for (_ <- 0 until 5) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(expected(-3.25).U)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }
}
