/*
 * ReMoZ | quantization | Binary64DivRneSpec
 *
 * - Match host IEEE binary64 division for selected SZp reciprocals.
 * - Match finite directed and seeded randomized quotients.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Directed and randomized arithmetic checks for the reusable binary64 divider. */
class Binary64DivRneSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary64DivRne"

  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & ((BigInt(1) << 64) - 1)

  private def divide(
      dut: Binary64DivRne,
      numerator: Double,
      denominator: Double,
      stallCycles: Int = 0
  ): BigInt = {
    dut.io.in.bits.numeratorBits.poke(bits(numerator).U)
    dut.io.in.bits.denominatorBits.poke(bits(denominator).U)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 200) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 200, "binary64 division did not terminate")
    val retained = dut.io.out.bits.storedBits.peek().litValue
    dut.clock.step(stallCycles)
    dut.io.out.valid.expect(true.B)
    dut.io.out.bits.storedBits.expect(retained.U)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
    retained
  }

  it should "match host IEEE binary64 division for selected SZp reciprocals" in {
    test(new Binary64DivRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      Seq(0.001f, 0.005f, 0.01f, 0.125f, 1.5f).foreach { bound =>
        val denominator = bound.toDouble
        assert(divide(dut, 1.0, denominator, stallCycles = 3) ==
          bits(1.0 / denominator))
      }
    }
  }

  it should "match finite directed and seeded randomized quotients" in {
    test(new Binary64DivRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      val directed = Seq(
        (7.0, 3.0), (-7.0, 3.0), (7.0, -3.0),
        (java.lang.Double.MIN_NORMAL, 2.0),
        (java.lang.Double.MIN_VALUE, 2.0),
        (java.lang.Double.MAX_VALUE, 2.0),
        (0.0, -2.0), (-0.0, 2.0)
      )
      directed.foreach { case (left, right) =>
        assert(divide(dut, left, right) == bits(left / right))
      }

      val random = new Random(0x643156L)
      for (_ <- 0 until 32) {
        val left = math.scalb(random.nextDouble() * 2.0 - 1.0,
          random.nextInt(120) - 60)
        val right = math.scalb(random.nextDouble() + 0.125,
          random.nextInt(80) - 40)
        assert(divide(dut, left, right) == bits(left / right))
      }
    }
  }

  it should "implement the contracted IEEE special-value and exception behavior" in {
    test(new Binary64DivRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      def rawDivide(numerator: BigInt, denominator: BigInt): (BigInt, BigInt) = {
        dut.io.in.bits.numeratorBits.poke(numerator.U)
        dut.io.in.bits.denominatorBits.poke(denominator.U)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 200) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 200, "binary64 special-value division timed out")
        val result = dut.io.out.bits.storedBits.peek().litValue
        val flags = dut.io.out.bits.exceptionFlags.peek().litValue
        dut.clock.step()
        (result, flags)
      }

      val positiveInf = bits(Double.PositiveInfinity)
      val negativeZero = bits(-0.0)
      val canonicalNaN = BigInt("7ff8000000000000", 16)
      val signalingNaN = BigInt("7ff0000000000001", 16)

      assert(rawDivide(bits(1.0), bits(0.0)) == (positiveInf, BigInt(8)))
      assert(rawDivide(bits(0.0), bits(0.0)) == (canonicalNaN, BigInt(16)))
      assert(rawDivide(positiveInf, positiveInf) == (canonicalNaN, BigInt(16)))
      assert(rawDivide(signalingNaN, bits(1.0)) == (canonicalNaN, BigInt(16)))
      assert(rawDivide(bits(java.lang.Double.MIN_VALUE), bits(2.0)) ==
        (bits(0.0), BigInt(3)))
      assert(rawDivide(negativeZero, bits(2.0)) ==
        (negativeZero, BigInt(0)))
    }
  }
}
