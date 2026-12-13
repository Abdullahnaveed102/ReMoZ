/*
 * ReMoZ | prediction | Binary32RestrictionPairAddRneSpec
 *
 * - Match both separately rounded accumulator expressions.
 * - Reject a negative weight and retain a valid stalled pair.
 */

package modularhwcomp.prediction

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Exact ordered-arithmetic, invalid-domain, and stall tests. */
class Binary32RestrictionPairAddRneSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def expected(
      middle: Float,
      left: Float,
      right: Float,
      leftWeight: Float,
      rightWeight: Float,
      reciprocal: Float): (Float, Float) = {
    val leftTerm = ((middle * leftWeight).toFloat * reciprocal).toFloat
    val rightTerm = ((middle * rightWeight).toFloat * reciprocal).toFloat
    ((left + leftTerm).toFloat, (right + rightTerm).toFloat)
  }

  private def drive(
      dut: Binary32RestrictionPairAddRne,
      request: (Float, Float, Float, Float, Float, Float)): Unit = {
    val (middle, left, right, leftWeight, rightWeight, reciprocal) = request
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.middleBits.poke(bits(middle).U)
    dut.io.in.bits.leftAccumulatorBits.poke(bits(left).U)
    dut.io.in.bits.rightAccumulatorBits.poke(bits(right).U)
    dut.io.in.bits.leftWeightBits.poke(bits(leftWeight).U)
    dut.io.in.bits.rightWeightBits.poke(bits(rightWeight).U)
    dut.io.in.bits.reciprocalWidthBits.poke(bits(reciprocal).U)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  behavior of "Binary32RestrictionPairAddRne"

  it should "match both separately rounded accumulator expressions" in {
    val cases = Seq(
      (2.0F, 1.0F, 3.0F, 0.5F, 0.5F, 1.0F),
      (-7.25F, 100.0F, -0.25F, 0.03125F, 0.015625F, 16.0F),
      (0.0009765625F, -9.0F, 4.0F, 0.875F, 0.125F, 0.5F))
    test(new Binary32RestrictionPairAddRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      cases.foreach { request =>
        drive(dut, request)
        var wait = 0
        while (!dut.io.out.valid.peek().litToBoolean && wait < 256) {
          dut.clock.step()
          wait += 1
        }
        assert(wait < 256, "restriction pair timed out")
        val result = expected(
          request._1, request._2, request._3,
          request._4, request._5, request._6)
        dut.io.out.bits.leftBits.expect(bits(result._1).U)
        dut.io.out.bits.rightBits.expect(bits(result._2).U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
    }
  }

  it should "reject a negative weight and retain a valid stalled pair" in {
    test(new Binary32RestrictionPairAddRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      val invalid = (2.0F, 1.0F, 3.0F, -0.5F, 0.5F, 1.0F)
      drive(dut, invalid)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.leftBits.expect(0.U)
      dut.io.out.bits.rightBits.expect(0.U)
      dut.io.out.bits.isValid.expect(false.B)
      dut.clock.step()

      val valid = (-7.25F, 100.0F, -0.25F, 0.03125F, 0.015625F, 16.0F)
      dut.io.out.ready.poke(false.B)
      drive(dut, valid)
      var wait = 0
      while (!dut.io.out.valid.peek().litToBoolean && wait < 256) {
        dut.clock.step()
        wait += 1
      }
      assert(wait < 256, "stalled restriction pair timed out")
      val result = expected(
        valid._1, valid._2, valid._3, valid._4, valid._5, valid._6)
      for (_ <- 0 until 5) {
        dut.io.out.bits.leftBits.expect(bits(result._1).U)
        dut.io.out.bits.rightBits.expect(bits(result._2).U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
