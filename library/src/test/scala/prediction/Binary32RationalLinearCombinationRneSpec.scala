/*
 * ReMoZ | prediction | Binary32RationalLinearCombinationRneSpec
 *
 * - Match separately rounded HPEZ numerators and true division.
 * - Reject zero denominators and noncanonical inactive lanes.
 */

package modularhwcomp.prediction

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ReadyValidLifecycleMonitor
import org.scalatest.flatspec.AnyFlatSpec

/** Exact-division, domain-rejection, and stall-retention checks. */
class Binary32RationalLinearCombinationRneSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val MaxTerms = 6

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def resultPayload(
      dut: Binary32RationalLinearCombinationRne): BigInt =
    dut.io.out.bits.storedBits.peek().litValue |
      (BigInt(if (dut.io.out.bits.isValid.peek().litToBoolean) 1 else 0) << 32) |
      (dut.io.out.bits.exceptionFlags.peek().litValue << 33)

  private def ordered(
      values: Seq[Float],
      coefficients: Seq[Float],
      denominator: Float): Float = {
    val products = values.zip(coefficients).map { case (value, coefficient) =>
      (value * coefficient).toFloat
    }
    val numerator = products.tail.foldLeft(products.head) {
      case (accumulator, product) => (accumulator + product).toFloat
    }
    (numerator / denominator).toFloat
  }

  private def drive(
      dut: Binary32RationalLinearCombinationRne,
      values: Seq[Float],
      coefficients: Seq[Float],
      denominator: Float,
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
    dut.io.in.bits.denominatorBits.poke(bits(denominator).U)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(
      dut: Binary32RationalLinearCombinationRne,
      limit: Int = 4096): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "rational binary32 combination timed out")
  }

  behavior of "Binary32RationalLinearCombinationRne"

  it should "match separately rounded HPEZ numerators and true division" in {
    val cases = Seq(
      (Seq(2.0F, 6.0F), Seq(1.0F, 1.0F), 2.0F),
      (Seq(2.0F, 6.0F, -1.0F), Seq(-1.0F, 6.0F, 3.0F), 8.0F),
      (Seq(1.25F, -2.0F, 3.5F, 4.25F),
        Seq(-3.0F, 23.0F, 23.0F, -3.0F), 40.0F),
      (Seq(-4.0F, 1.25F, 2.5F, -0.75F, 3.0F, 8.5F),
        Seq(3.0F, -18.0F, 46.0F, 46.0F, -18.0F, 3.0F), 62.0F))
    test(new Binary32RationalLinearCombinationRne(MaxTerms)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      cases.foreach { case (values, coefficients, denominator) =>
        drive(dut, values, coefficients, denominator)
        waitForResult(dut)
        dut.io.out.bits.storedBits.expect(
          bits(ordered(values, coefficients, denominator)).U)
        dut.io.out.bits.isValid.expect(true.B)
        assert((dut.io.out.bits.exceptionFlags.peek().litValue & 0x1c) == 0,
          "valid rational interpolation raised a fatal IEEE exception")
        dut.clock.step()
      }
    }
  }

  it should "reject zero denominators and noncanonical inactive lanes" in {
    test(new Binary32RationalLinearCombinationRne(MaxTerms)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      drive(dut, Seq(1.0F, 2.0F), Seq(1.0F, 1.0F), 0.0F)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(0.U)
      dut.io.out.bits.isValid.expect(false.B)
      dut.clock.step()

      drive(
        dut,
        Seq(1.0F, 2.0F),
        Seq(1.0F, 1.0F),
        3.0F,
        inactiveOverride = Some((5, 1.0F, 0.0F)))
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(0.U)
      dut.io.out.bits.isValid.expect(false.B)
    }
  }

  it should "retain the complete quotient under output backpressure" in {
    val values = Seq(1.25F, -2.0F, 3.5F, 4.25F)
    val coefficients = Seq(-3.0F, 23.0F, 23.0F, -3.0F)
    val denominator = 40.0F
    val expected = bits(ordered(values, coefficients, denominator))
    test(new Binary32RationalLinearCombinationRne(MaxTerms)) { dut =>
      val lifecycle = new ReadyValidLifecycleMonitor(
        "Binary32RationalLinearCombinationRne.out")
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      drive(dut, values, coefficients, denominator)
      waitForResult(dut)
      for (_ <- 0 until 7) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(expected.U)
        dut.io.out.bits.isValid.expect(true.B)
        lifecycle.observe(
          valid = dut.io.out.valid.peek().litToBoolean,
          ready = dut.io.out.ready.peek().litToBoolean,
          payload = resultPayload(dut))
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      lifecycle.observe(
        valid = dut.io.out.valid.peek().litToBoolean,
        ready = dut.io.out.ready.peek().litToBoolean,
        payload = resultPayload(dut))
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      assert(lifecycle.transferCount == 1)
      lifecycle.requireDrained()
    }
  }

  it should "discard a reserved transaction on reset and restart cleanly" in {
    test(new Binary32RationalLinearCombinationRne(MaxTerms)) { dut =>
      val lifecycle = new ReadyValidLifecycleMonitor(
        "Binary32RationalLinearCombinationRne.out")
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      drive(dut, Seq(2.0F, 6.0F), Seq(1.0F, 1.0F), 2.0F)
      waitForResult(dut)
      lifecycle.observe(
        valid = true, ready = false,
        payload = resultPayload(dut))
      dut.clock.step()

      dut.reset.poke(true.B)
      lifecycle.observe(
        valid = dut.io.out.valid.peek().litToBoolean,
        ready = false,
        payload = resultPayload(dut),
        reset = true)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.io.out.valid.expect(false.B)

      dut.io.out.ready.poke(true.B)
      drive(dut, Seq(3.0F, 9.0F), Seq(1.0F, 1.0F), 3.0F)
      waitForResult(dut)
      dut.io.out.bits.storedBits.expect(bits(4.0F).U)
      lifecycle.observe(
        valid = dut.io.out.valid.peek().litToBoolean,
        ready = dut.io.out.ready.peek().litToBoolean,
        payload = resultPayload(dut))
      dut.clock.step()
      assert(lifecycle.resetCount == 1)
      assert(lifecycle.transferCount == 1)
      lifecycle.requireDrained()
    }
  }
}
