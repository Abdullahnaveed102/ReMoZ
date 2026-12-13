/*
 * ReMoZ | quantization | Binary32SignedCoefficientScaleAddRneSpec
 *
 * - Match independently rounded binary64 multiply-add then binary32.
 * - Reject nonfinite predictions and nonpositive or nonfinite scales.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Mixed-precision C-expression equivalence and handshake tests. */
class Binary32SignedCoefficientScaleAddRneSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits32(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def bits64(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) &
      ((BigInt(1) << 64) - 1)

  private def drive(
      dut: Binary32SignedCoefficientScaleAddRne,
      predictionBits: BigInt,
      coefficient: Int,
      scaleBits: BigInt): Unit = {
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.predictionBits.poke(predictionBits.U)
    dut.io.in.bits.coefficient.poke(coefficient.S)
    dut.io.in.bits.scaleBits.poke(scaleBits.U)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(
      dut: Binary32SignedCoefficientScaleAddRne): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 4096) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 4096, "mixed-precision reconstruction timed out")
  }

  behavior of "Binary32SignedCoefficientScaleAddRne"

  it should "match independently rounded binary64 multiply-add then binary32" in {
    val cases = Seq(
      (1.25F, 0, 1.0e-4),
      (21.963453F, 18837, 3.3333333333333335e-5),
      (-5.5F, -65534, 4.4444444444444447e-5),
      (1000.0F, Int.MinValue, 1.0e-10),
      (-1000.0F, Int.MaxValue, 1.0e-10))
    test(new Binary32SignedCoefficientScaleAddRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      cases.foreach { case (prediction, coefficient, scale) =>
        val product = coefficient.toDouble * scale
        val sum = prediction.toDouble + product
        val expected = sum.toFloat
        drive(dut, bits32(prediction), coefficient, bits64(scale))
        waitForResult(dut)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.reconstructedBits.expect(bits32(expected).U)
        dut.clock.step()
      }
    }
  }

  it should "reject nonfinite predictions and nonpositive or nonfinite scales" in {
    val invalid = Seq(
      (bits32(Float.NaN), bits64(1.0e-4)),
      (bits32(1.0F), bits64(0.0)),
      (bits32(1.0F), bits64(-1.0e-4)),
      (bits32(1.0F), bits64(Double.PositiveInfinity)))
    test(new Binary32SignedCoefficientScaleAddRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      invalid.foreach { case (prediction, scale) =>
        drive(dut, prediction, 7, scale)
        waitForResult(dut)
        dut.io.out.bits.isValid.expect(false.B)
        dut.io.out.bits.reconstructedBits.expect(0.U)
        dut.clock.step()
      }
    }
  }

  it should "hold every output field stable under backpressure" in {
    test(new Binary32SignedCoefficientScaleAddRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      val prediction = 12.25F
      val coefficient = -32766
      val scale = 6.666666666666667e-5
      val expected =
        (prediction.toDouble + coefficient.toDouble * scale).toFloat
      drive(dut, bits32(prediction), coefficient, bits64(scale))
      waitForResult(dut)
      for (_ <- 0 until 7) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.reconstructedBits.expect(bits32(expected).U)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }
}
