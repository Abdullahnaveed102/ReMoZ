/*
 * ReMoZ | prediction | Binary32TridiagonalRowApplyRneSpec
 *
 * - Match separately rounded endpoint and interior row order.
 * - Return the canonical invalid record for nonfinite input.
 */

package modularhwcomp.prediction

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Exact endpoint/interior, rejection, reuse, and stall checks. */
class Binary32TridiagonalRowApplyRneSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private final case class Request(
      lower: Float, center: Float, upper: Float,
      a: Float, b: Float, c: Float,
      hasLower: Boolean, hasUpper: Boolean)

  private def expected(request: Request): Float = {
    val middle = (request.center * request.b).toFloat
    val initial = if (request.hasLower) {
      val lower = (request.lower * request.a).toFloat
      (lower + middle).toFloat
    } else middle
    if (request.hasUpper) {
      val upper = (request.upper * request.c).toFloat
      (initial + upper).toFloat
    } else initial
  }

  private def send(
      dut: Binary32TridiagonalRowApplyRne,
      request: Request,
      stall: Boolean = false): BigInt = {
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.lowerValueBits.poke(bits(request.lower).U)
    dut.io.in.bits.centerValueBits.poke(bits(request.center).U)
    dut.io.in.bits.upperValueBits.poke(bits(request.upper).U)
    dut.io.in.bits.lowerCoefficientBits.poke(bits(request.a).U)
    dut.io.in.bits.diagonalCoefficientBits.poke(bits(request.b).U)
    dut.io.in.bits.upperCoefficientBits.poke(bits(request.c).U)
    dut.io.in.bits.hasLower.poke(request.hasLower.B)
    dut.io.in.bits.hasUpper.poke(request.hasUpper.B)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 300) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 300)
    dut.io.out.bits.isValid.expect(true.B)
    dut.io.out.bits.storedBits.expect(bits(expected(request)).U)
    if (stall) {
      dut.io.out.ready.poke(false.B)
      val held = dut.io.out.bits.storedBits.peek().litValue
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(held.U)
    }
    val observed = dut.io.out.bits.storedBits.peek().litValue
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    observed
  }

  behavior of "Binary32TridiagonalRowApplyRne"

  it should "match separately rounded endpoint and interior row order" in {
    test(new Binary32TridiagonalRowApplyRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      Seq(
        Request(0.0F, 1.25F, -2.5F, 0.0F, 1.0F / 3.0F,
          1.0F / 6.0F, false, true),
        Request(-3.0F, 2.0F, 7.0F, 0.125F, 0.25F,
          0.0625F, true, true),
        Request(9.0F, -1.75F, 0.0F, 1.0F / 6.0F,
          1.0F / 3.0F, 0.0F, true, false),
        Request(0.0F, -0.0F, 0.0F, 0.0F, 1.0F,
          0.0F, false, false)).zipWithIndex.foreach { case (request, index) =>
          send(dut, request, stall = index == 1)
        }
    }
  }

  it should "return the canonical invalid record for nonfinite input" in {
    test(new Binary32TridiagonalRowApplyRne) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.lowerValueBits.poke(bits(0.0F).U)
      dut.io.in.bits.centerValueBits.poke("h7f800000".U)
      dut.io.in.bits.upperValueBits.poke(bits(0.0F).U)
      dut.io.in.bits.lowerCoefficientBits.poke(bits(0.0F).U)
      dut.io.in.bits.diagonalCoefficientBits.poke(bits(1.0F).U)
      dut.io.in.bits.upperCoefficientBits.poke(bits(0.0F).U)
      dut.io.in.bits.hasLower.poke(false.B)
      dut.io.in.bits.hasUpper.poke(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.out.bits.storedBits.expect(0.U)
    }
  }
}
