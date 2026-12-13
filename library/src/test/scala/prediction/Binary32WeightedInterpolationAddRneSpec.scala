/*
 * ReMoZ | prediction | Binary32WeightedInterpolationAddRneSpec
 *
 * - Match the separately rounded expression exactly.
 * - Reject nonfinite values negative weights and invalid widths.
 */

package modularhwcomp.prediction

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Directed operation-order, invalid-domain, and output-stall checks. */
class Binary32WeightedInterpolationAddRneSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def ordered(
      target: Float,
      left: Float,
      right: Float,
      leftWeight: Float,
      rightWeight: Float,
      reciprocal: Float): Float = {
    val leftProduct = (left * leftWeight).toFloat
    val rightProduct = (right * rightWeight).toFloat
    val sum = (leftProduct + rightProduct).toFloat
    val scaled = (sum * reciprocal).toFloat
    (target + scaled).toFloat
  }

  private def drive(
      dut: Binary32WeightedInterpolationAddRne,
      request: (Float, Float, Float, Float, Float, Float)): Unit = {
    val (target, left, right, lw, rw, reciprocal) = request
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.targetBits.poke(bits(target).U)
    dut.io.in.bits.leftBits.poke(bits(left).U)
    dut.io.in.bits.rightBits.poke(bits(right).U)
    dut.io.in.bits.leftWeightBits.poke(bits(lw).U)
    dut.io.in.bits.rightWeightBits.poke(bits(rw).U)
    dut.io.in.bits.reciprocalWidthBits.poke(bits(reciprocal).U)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  behavior of "Binary32WeightedInterpolationAddRne"

  it should "match the separately rounded expression exactly" in {
    val cases = Seq(
      (0.0F, 1.0F, 3.0F, 0.5F, 0.5F, 1.0F),
      (0.25F, -2.5F, 9.75F, 0.03125F, 0.015625F, 16.0F),
      (-10.0F, 12345.25F, -0.0009765625F, 0.125F, 0.875F, 0.5F))
    test(new Binary32WeightedInterpolationAddRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      cases.foreach { request =>
        drive(dut, request)
        var wait = 0
        while (!dut.io.out.valid.peek().litToBoolean && wait < 256) {
          dut.clock.step()
          wait += 1
        }
        assert(wait < 256, "weighted interpolation timed out")
        dut.io.out.bits.storedBits.expect(bits(ordered(
          request._1, request._2, request._3,
          request._4, request._5, request._6)).U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
    }
  }

  it should "reject nonfinite values negative weights and invalid widths" in {
    val nan = java.lang.Float.intBitsToFloat(0x7fc12345)
    val cases = Seq(
      (nan, 1.0F, 2.0F, 0.5F, 0.5F, 1.0F),
      (0.0F, 1.0F, 2.0F, -0.5F, 0.5F, 1.0F),
      (0.0F, 1.0F, 2.0F, 0.5F, 0.5F, 0.0F))
    test(new Binary32WeightedInterpolationAddRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      cases.foreach { request =>
        drive(dut, request)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(0.U)
        dut.io.out.bits.isValid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "retain the complete result under output backpressure" in {
    val request = (0.25F, -2.5F, 9.75F, 0.03125F, 0.015625F, 16.0F)
    test(new Binary32WeightedInterpolationAddRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      drive(dut, request)
      var wait = 0
      while (!dut.io.out.valid.peek().litToBoolean && wait < 256) {
        dut.clock.step()
        wait += 1
      }
      assert(wait < 256, "stalled weighted interpolation timed out")
      for (_ <- 0 until 5) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(bits(ordered(
          request._1, request._2, request._3,
          request._4, request._5, request._6)).U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
