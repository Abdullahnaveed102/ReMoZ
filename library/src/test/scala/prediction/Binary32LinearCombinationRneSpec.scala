/*
 * ReMoZ | prediction | Binary32LinearCombinationRneSpec
 *
 * - Match HPEZ cubic formulas with explicit operation order.
 * - Reject invalid term counts and noncanonical inactive lanes.
 */

package modularhwcomp.prediction

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Directed HPEZ-kernel, domain-rejection, and stall-retention checks. */
class Binary32LinearCombinationRneSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val MaxTerms = 6

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def ordered(
      values: Seq[Float],
      coefficients: Seq[Float],
      scale: Float): Float = {
    val products = values.zip(coefficients).map { case (value, coefficient) =>
      (value * coefficient).toFloat
    }
    val sum = products.tail.foldLeft(products.head) { case (acc, product) =>
      (acc + product).toFloat
    }
    (sum * scale).toFloat
  }

  private def drive(
      dut: Binary32LinearCombinationRne,
      values: Seq[Float],
      coefficients: Seq[Float],
      scale: Float,
      inactiveOverride: Option[(Int, Float, Float)] = None): Unit = {
    require(values.size == coefficients.size)
    require(values.nonEmpty && values.size <= MaxTerms)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.nTerms.poke(values.size.U)
    (0 until MaxTerms).foreach { index =>
      dut.io.in.bits.valueBits(index).poke(0.U)
      dut.io.in.bits.coefficientBits(index).poke(0.U)
    }
    values.indices.foreach { index =>
      dut.io.in.bits.valueBits(index).poke(bits(values(index)).U)
      dut.io.in.bits.coefficientBits(index)
        .poke(bits(coefficients(index)).U)
    }
    inactiveOverride.foreach { case (index, value, coefficient) =>
      dut.io.in.bits.valueBits(index).poke(bits(value).U)
      dut.io.in.bits.coefficientBits(index).poke(bits(coefficient).U)
    }
    dut.io.in.bits.finalScaleBits.poke(bits(scale).U)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(
      dut: Binary32LinearCombinationRne,
      limit: Int = 2048): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "binary32 linear combination timed out")
  }

  behavior of "Binary32LinearCombinationRne"

  it should "match HPEZ cubic formulas with explicit operation order" in {
    val cases = Seq(
      (
        Seq(1.25F, -2.0F, 3.5F, 4.25F),
        Seq(-3.0F, 23.0F, 23.0F, -3.0F),
        1.0F / 40.0F),
      (
        Seq(1.25F, -2.0F, 3.5F, 4.25F),
        Seq(-1.0F, 9.0F, 9.0F, -1.0F),
        1.0F / 16.0F),
      (
        Seq(-4.0F, 1.25F, 2.5F, -0.75F, 3.0F, 8.5F),
        Seq(3.0F, -18.0F, 46.0F, 46.0F, -18.0F, 3.0F),
        1.0F / 62.0F))
    test(new Binary32LinearCombinationRne(MaxTerms)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      cases.foreach { case (values, coefficients, scale) =>
        drive(dut, values, coefficients, scale)
        waitForResult(dut)
        dut.io.out.bits.storedBits.expect(
          bits(ordered(values, coefficients, scale)).U)
        dut.io.out.bits.isValid.expect(true.B)
        assert((dut.io.out.bits.exceptionFlags.peek().litValue & 0x1c) == 0,
          "valid HPEZ interpolation raised a fatal IEEE exception")
        dut.clock.step()
      }
    }
  }

  it should "reject invalid term counts and noncanonical inactive lanes" in {
    test(new Binary32LinearCombinationRne(MaxTerms)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      (0 until MaxTerms).foreach { index =>
        dut.io.in.bits.valueBits(index).poke(0.U)
        dut.io.in.bits.coefficientBits(index).poke(0.U)
      }
      dut.io.in.bits.nTerms.poke(0.U)
      dut.io.in.bits.finalScaleBits.poke(bits(1.0F).U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(0.U)
      dut.io.out.bits.isValid.expect(false.B)
      dut.clock.step()

      drive(
        dut,
        Seq(1.0F, 2.0F),
        Seq(1.0F, 1.0F),
        1.0F,
        inactiveOverride = Some((5, 1.0F, 0.0F)))
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(0.U)
      dut.io.out.bits.isValid.expect(false.B)
    }
  }

  it should "retain the complete result under output backpressure" in {
    val values = Seq(1.25F, -2.0F, 3.5F, 4.25F)
    val coefficients = Seq(-3.0F, 23.0F, 23.0F, -3.0F)
    val scale = 1.0F / 40.0F
    val expected = bits(ordered(values, coefficients, scale))
    test(new Binary32LinearCombinationRne(MaxTerms)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      drive(dut, values, coefficients, scale)
      waitForResult(dut)
      for (_ <- 0 until 7) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(expected.U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }
}
