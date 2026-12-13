/*
 * ReMoZ | quantization | Binary64AddSubRneIterativeSpec
 *
 * - Match directed IEEE binary64 additions and subtractions.
 * - Match randomized finite host operations exactly.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Exact arithmetic, exception, and handshake checks for binary64 add/sub. */
class Binary64AddSubRneIterativeSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary64AddSubRneIterative"

  private val Mask = (BigInt(1) << 64) - 1

  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & Mask

  private def value(bits: BigInt): Double =
    java.lang.Double.longBitsToDouble((bits & Mask).longValue)

  private def transact(
      dut: Binary64AddSubRneIterative,
      lhs: BigInt,
      rhs: BigInt,
      subtract: Boolean,
      stallCycles: Int = 0
  ): (BigInt, BigInt) = {
    dut.io.in.bits.lhsBits.poke(lhs.U)
    dut.io.in.bits.rhsBits.poke(rhs.U)
    dut.io.in.bits.subtract.poke(subtract.B)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 32) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 32, "binary64 add/sub request timed out")
    dut.io.out.ready.poke(false.B)
    val heldBits = dut.io.out.bits.storedBits.peek().litValue
    val heldFlags = dut.io.out.bits.exceptionFlags.peek().litValue
    for (_ <- 0 until stallCycles) {
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(heldBits.U)
      dut.io.out.bits.exceptionFlags.expect(heldFlags.U)
    }
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    (heldBits, heldFlags)
  }

  private def expectHost(
      dut: Binary64AddSubRneIterative,
      lhs: BigInt,
      rhs: BigInt,
      subtract: Boolean,
      stallCycles: Int = 0
  ): Unit = {
    val host = if (subtract) value(lhs) - value(rhs) else value(lhs) + value(rhs)
    val expected = bits(host)
    val observed = transact(dut, lhs, rhs, subtract, stallCycles)._1
    if (host.isNaN) {
      assert(value(observed).isNaN)
      assert((observed & BigInt("0008000000000000", 16)) != 0)
    } else {
      assert(observed == expected,
        f"lhs=0x$lhs%016x rhs=0x$rhs%016x sub=$subtract " +
          f"expected=0x$expected%016x observed=0x$observed%016x")
    }
  }

  it should "match directed IEEE binary64 additions and subtractions" in {
    test(new Binary64AddSubRneIterative) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val cases = Seq(
        (bits(1.0), bits(2.0), false),
        (bits(1.0), bits(2.0), true),
        (bits(0.0), bits(-0.0), false),
        (bits(-0.0), bits(-0.0), false),
        (bits(java.lang.Double.MIN_VALUE), bits(java.lang.Double.MIN_VALUE), false),
        (bits(java.lang.Double.MIN_NORMAL), bits(java.lang.Double.MIN_VALUE), true),
        (bits(1.0), bits(math.scalb(1.0, -53)), false),
        (bits(1.0), bits(3.0 * math.scalb(1.0, -53)), false),
        (bits(Double.MaxValue), bits(Double.MaxValue), false),
        (bits(Double.PositiveInfinity), bits(1.0), false),
        (bits(Double.PositiveInfinity), bits(Double.PositiveInfinity), true),
        (BigInt("7ff0000000000001", 16), bits(1.0), false)
      )
      cases.zipWithIndex.foreach { case ((lhs, rhs, subtract), index) =>
        expectHost(dut, lhs, rhs, subtract, stallCycles = index % 4)
      }

      val (_, invalid) = transact(
        dut, bits(Double.PositiveInfinity), bits(Double.PositiveInfinity),
        subtract = true)
      assert((invalid & 0x10) != 0)
      val (_, overflow) = transact(
        dut, bits(Double.MaxValue), bits(Double.MaxValue), subtract = false)
      assert((overflow & 0x05) == 0x05)
    }
  }

  it should "match randomized finite host operations exactly" in {
    test(new Binary64AddSubRneIterative) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0x53504552523634L)
      var checked = 0
      while (checked < 1000) {
        val lhs = BigInt(random.nextLong()) & Mask
        val rhs = BigInt(random.nextLong()) & Mask
        val lhsExponent = (lhs >> 52) & 0x7ff
        val rhsExponent = (rhs >> 52) & 0x7ff
        if (lhsExponent != 0x7ff && rhsExponent != 0x7ff) {
          expectHost(dut, lhs, rhs, random.nextBoolean())
          checked += 1
        }
      }
    }
  }

  it should "reproduce SPERR's exact FP32-to-binary64 mean accumulation" in {
    test(new Binary64AddSubRneIterative) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val source = (0 until 256).map(index =>
        ((index % 37) - 18).toFloat / 7.0f)
      var expected = 0.0
      var observed = bits(0.0)
      source.zipWithIndex.foreach { case (sample, index) =>
        expected += sample.toDouble
        val output = transact(
          dut, observed, bits(sample.toDouble), subtract = false,
          stallCycles = index % 3)
        observed = output._1
        assert(observed == bits(expected), s"mean sum diverged at index $index")
      }
      assert(observed == bits(source.foldLeft(0.0)(_ + _.toDouble)))
    }
  }
}
