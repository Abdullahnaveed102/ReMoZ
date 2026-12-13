/*
 * ReMoZ | adapters | Binary64NearestEvenIntegerConversionsSpec
 *
 * - Match llrint nearest-even semantics on directed ties and ranges.
 * - Reject non-finite and out-of-range values canonically.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class Binary64NearestEvenIntegerConversionsSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val Mask64 = (BigInt(1) << 64) - 1

  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & Mask64

  private def signedBits(value: Long): BigInt = BigInt(value) & Mask64

  behavior of "Binary64ToSignedInt64Rne"

  private def toSigned(
      dut: Binary64ToSignedInt64Rne,
      raw: BigInt): (BigInt, Boolean, Boolean) = {
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.storedBits.poke(raw.U)
    dut.io.out.ready.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 80) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 80, "binary64-to-signed64 conversion timed out")
    dut.io.out.valid.expect(true.B)
    val result = (
      dut.io.out.bits.valueBits.peek().litValue,
      dut.io.out.bits.isValid.peek().litToBoolean,
      dut.io.out.bits.inexact.peek().litToBoolean)
    dut.clock.step()
    result
  }

  it should "match llrint nearest-even semantics on directed ties and ranges" in {
    test(new Binary64ToSignedInt64Rne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val cases = Seq(
        0.0 -> 0L, -0.0 -> 0L,
        0.5 -> 0L, 1.5 -> 2L, 2.5 -> 2L, 3.5 -> 4L,
        -0.5 -> 0L, -1.5 -> -2L, -2.5 -> -2L, -3.5 -> -4L,
        13151.49 -> 13151L, -13151.51 -> -13152L,
        (Math.scalb(1.0, 62) - 512.0) -> ((1L << 62) - 512L),
        -Math.scalb(1.0, 63) -> Long.MinValue)
      cases.foreach { case (value, expected) =>
        val observed = toSigned(dut, bits(value))
        assert(observed._1 == signedBits(expected), value.toString)
        assert(observed._2, value.toString)
        assert(observed._3 == (value != expected.toDouble), value.toString)
      }
    }
  }

  it should "reject non-finite and out-of-range values canonically" in {
    test(new Binary64ToSignedInt64Rne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      Seq(
        Double.PositiveInfinity, Double.NegativeInfinity, Double.NaN,
        Math.scalb(1.0, 63), -Math.scalb(1.0, 64)
      ).foreach { value =>
        assert(toSigned(dut, bits(value)) == (BigInt(0), false, false),
          value.toString)
      }
    }
  }

  it should "match seeded in-range integral and half-integral values" in {
    test(new Binary64ToSignedInt64Rne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0x53504552524cL)
      for (_ <- 0 until 2000) {
        val whole = random.nextInt(2000000) - 1000000
        val fraction = random.nextInt(3) match {
          case 0 => 0.0
          case 1 => 0.5
          case _ => -0.5
        }
        val value = whole.toDouble + fraction
        val expected = Math.rint(value).toLong
        val observed = toSigned(dut, bits(value))
        assert(observed._1 == signedBits(expected), value.toString)
        assert(observed._2, value.toString)
        assert(observed._3 == (value != expected.toDouble), value.toString)
      }
    }
  }

  behavior of "UnsignedInt64ToBinary64Rne"

  private def toDouble(
      dut: UnsignedInt64ToBinary64Rne,
      value: BigInt): (BigInt, BigInt) = {
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.value.poke(value.U)
    dut.io.out.ready.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    dut.io.out.valid.expect(true.B)
    val result = (dut.io.out.bits.storedBits.peek().litValue,
      dut.io.out.bits.exceptionFlags.peek().litValue)
    dut.clock.step()
    result
  }

  it should "match host unsigned conversion across exact and rounded regions" in {
    test(new UnsignedInt64ToBinary64Rne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val values = Seq(
        BigInt(0) -> false,
        BigInt(1) -> false,
        ((BigInt(1) << 53) - 1) -> false,
        (BigInt(1) << 53) -> false,
        ((BigInt(1) << 53) + 1) -> true,
        ((BigInt(1) << 63) - 1) -> true,
        (BigInt(1) << 63) -> false,
        Mask64 -> true)
      values.foreach { case (value, inexact) =>
        val expected = java.lang.Double.parseDouble(value.toString)
        val observed = toDouble(dut, value)
        assert(observed._1 == bits(expected), value.toString)
        assert(observed._2 == (if (inexact) 1 else 0),
          value.toString)
      }
    }
  }
}
