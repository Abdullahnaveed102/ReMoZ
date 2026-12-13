/*
 * ReMoZ | quantization | Binary32Binary64AbsoluteErrorCheckerSpec
 *
 * - Match FP32 subtraction promoted exactly for FP64 comparison.
 * - Reject nonfinite operands and invalid bounds.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Exact mixed-precision predicate and handshake tests. */
class Binary32Binary64AbsoluteErrorCheckerSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits32(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def bits64(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) &
      ((BigInt(1) << 64) - 1)

  private def drive(
      dut: Binary32Binary64AbsoluteErrorChecker,
      originalBits: BigInt,
      reconstructedBits: BigInt,
      errorBoundBits: BigInt): Unit = {
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.originalBits.poke(originalBits.U)
    dut.io.in.bits.reconstructedBits.poke(reconstructedBits.U)
    dut.io.in.bits.errorBoundBits.poke(errorBoundBits.U)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(
      dut: Binary32Binary64AbsoluteErrorChecker): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 1024) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1024, "absolute-error check timed out")
  }

  behavior of "Binary32Binary64AbsoluteErrorChecker"

  it should "match FP32 subtraction promoted exactly for FP64 comparison" in {
    val cases = Seq(
      (1.0F, 1.0F, 1.0e-8),
      (1.0F, java.lang.Math.nextUp(1.0F), 1.0e-7),
      (1.0F, java.lang.Math.nextUp(1.0F), 1.2e-7),
      (-3.5F, -3.5001F, 1.0e-4),
      (0.0F, java.lang.Float.MIN_VALUE, 1.0e-50))
    test(new Binary32Binary64AbsoluteErrorChecker) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      cases.foreach { case (original, reconstructed, bound) =>
        val fp32Difference = (reconstructed - original).toFloat
        val expected = Math.abs(fp32Difference).toDouble <= bound
        drive(dut, bits32(original), bits32(reconstructed), bits64(bound))
        waitForResult(dut)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.withinBound.expect(expected.B)
        dut.io.out.bits.status.expect(
          if (expected) StreamStatus.Success
          else StreamStatus.ErrorBoundViolation)
        dut.clock.step()
      }
    }
  }

  it should "reject nonfinite operands and invalid bounds" in {
    val invalid = Seq(
      (bits32(Float.NaN), bits32(1.0F), bits64(1.0e-4)),
      (bits32(1.0F), bits32(Float.PositiveInfinity), bits64(1.0e-4)),
      (bits32(1.0F), bits32(1.0F), bits64(0.0)),
      (bits32(1.0F), bits32(1.0F), bits64(-1.0e-4)))
    test(new Binary32Binary64AbsoluteErrorChecker) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      invalid.foreach { case (original, reconstructed, bound) =>
        drive(dut, original, reconstructed, bound)
        waitForResult(dut)
        dut.io.out.bits.isValid.expect(false.B)
        dut.io.out.bits.withinBound.expect(false.B)
        dut.io.out.bits.status.expect(
          if (bound == bits64(0.0) || bound == bits64(-1.0e-4))
            StreamStatus.UnsupportedConfig
          else StreamStatus.MalformedStream)
        dut.clock.step()
      }
    }
  }

  it should "retain its decision under backpressure" in {
    test(new Binary32Binary64AbsoluteErrorChecker) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      drive(dut, bits32(8.0F), bits32(8.00005F), bits64(1.0e-4))
      waitForResult(dut)
      for (_ <- 0 until 7) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.withinBound.expect(true.B)
        dut.io.out.bits.status.expect(StreamStatus.Success)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }
}
