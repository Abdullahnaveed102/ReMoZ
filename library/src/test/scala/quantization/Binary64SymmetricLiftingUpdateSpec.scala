/*
 * ReMoZ | quantization | Binary64SymmetricLiftingUpdateSpec
 *
 * - Match every pinned SPERR CDF coefficient and both update signs.
 * - Match randomized ordered binary64 updates exactly.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Exact ordered-operation checks for the reusable lifting update. */
class Binary64SymmetricLiftingUpdateSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary64SymmetricLiftingUpdate"

  private val Mask = (BigInt(1) << 64) - 1
  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & Mask

  private def transact(
      dut: Binary64SymmetricLiftingUpdate,
      center: Double,
      left: Double,
      right: Double,
      coefficient: Double,
      subtract: Boolean,
      stall: Int
  ): (BigInt, BigInt) = {
    dut.io.in.bits.centerBits.poke(bits(center).U)
    dut.io.in.bits.leftBits.poke(bits(left).U)
    dut.io.in.bits.rightBits.poke(bits(right).U)
    dut.io.in.bits.coefficientBits.poke(bits(coefficient).U)
    dut.io.in.bits.subtractProduct.poke(subtract.B)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var timeout = 0
    while (!dut.io.out.valid.peek().litToBoolean && timeout < 128) {
      dut.clock.step()
      timeout += 1
    }
    assert(timeout < 128, "lifting update timed out")
    dut.io.out.ready.poke(false.B)
    val result = dut.io.out.bits.storedBits.peek().litValue
    val flags = dut.io.out.bits.exceptionFlags.peek().litValue
    for (_ <- 0 until stall) {
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(result.U)
      dut.io.out.bits.exceptionFlags.expect(flags.U)
    }
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    (result, flags)
  }

  it should "match every pinned SPERR CDF coefficient and both update signs" in {
    test(new Binary64SymmetricLiftingUpdate) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val coefficients = Seq(
        -1.5861343420594238,
        -0.052980118573376651,
        0.88291107552850334,
        0.44350685204498302,
        1.1496043988602962,
        0.86986445162473958
      )
      coefficients.zipWithIndex.foreach { case (coefficient, index) =>
        for (subtract <- Seq(false, true)) {
          val center = 3.125 + index
          val left = -1.75 + index / 3.0
          val right = 0.625 - index / 5.0
          val sum = left + right
          val product = coefficient * sum
          val expected = if (subtract) center - product else center + product
          val observed = transact(
            dut, center, left, right, coefficient, subtract, index % 4)._1
          assert(observed == bits(expected),
            s"coefficient index $index subtract=$subtract diverged")
        }
      }
    }
  }

  it should "match randomized ordered binary64 updates exactly" in {
    test(new Binary64SymmetricLiftingUpdate) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0x4344463937535045L)
      for (index <- 0 until 160) {
        def finite(): Double = math.scalb(
          random.nextDouble() * 2.0 - 1.0, random.nextInt(80) - 40)
        val center = finite()
        val left = finite()
        val right = finite()
        val coefficient = random.nextDouble() * 4.0 - 2.0
        val subtract = random.nextBoolean()
        val sum = left + right
        val product = coefficient * sum
        val expected = if (subtract) center - product else center + product
        val observed = transact(
          dut, center, left, right, coefficient, subtract, index % 3)._1
        assert(observed == bits(expected), s"random update $index diverged")
      }
    }
  }

  it should "accumulate exceptional flags from intermediate operations" in {
    test(new Binary64SymmetricLiftingUpdate) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val (_, flags) = transact(
        dut,
        center = 1.0,
        left = Double.MaxValue,
        right = Double.MaxValue,
        coefficient = 0.0,
        subtract = false,
        stall = 2)
      assert((flags & 0x15) != 0,
        "overflow/inexact neighbor sum and invalid infinity*zero must be visible")
    }
  }
}
