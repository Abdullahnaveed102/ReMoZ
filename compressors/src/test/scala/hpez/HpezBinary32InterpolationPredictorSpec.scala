/*
 * ReMoZ | hpez | HpezBinary32InterpolationPredictorSpec
 *
 * - Match every retained HPEZ interpolation formula exactly.
 * - Reject a noncanonical inactive operand lane.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Exact formula, malformed-record, and output-stall checks. */
class HpezBinary32InterpolationPredictorSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  import HpezBinary32InterpolationKind._

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def ordered(
      values: Seq[Float],
      coefficients: Seq[Float],
      denominator: Float): Float = {
    val products = values.zip(coefficients).map { case (value, coefficient) =>
      (value * coefficient).toFloat
    }
    val sum = products.tail.foldLeft(products.head) { case (acc, product) =>
      (acc + product).toFloat
    }
    (sum / denominator).toFloat
  }

  private final case class Formula(
      kind: HpezBinary32InterpolationKind.Type,
      operands: Seq[Float],
      values: Seq[Float],
      coefficients: Seq[Float],
      denominator: Float)

  private val formulas = Seq(
    Formula(Linear, Seq(2.0F, 6.0F),
      Seq(2.0F, 6.0F), Seq(1.0F, 1.0F), 2.0F),
    Formula(CopyLeft, Seq(2.0F),
      Seq(2.0F), Seq(1.0F), 1.0F),
    Formula(LinearExtrapolate, Seq(2.0F, 6.0F),
      Seq(2.0F, 6.0F), Seq(-0.5F, 1.5F), 1.0F),
    Formula(Lorenzo, Seq(2.0F, 6.0F),
      Seq(6.0F, 2.0F), Seq(2.0F, -1.0F), 1.0F),
    Formula(QuadraticFront, Seq(2.0F, 6.0F, -1.0F),
      Seq(2.0F, 6.0F, -1.0F), Seq(3.0F, 6.0F, -1.0F), 8.0F),
    Formula(QuadraticFrontAdjacent, Seq(2.0F, 6.0F, -1.0F),
      Seq(2.0F, 6.0F, -1.0F), Seq(1.0F, 3.0F, -1.0F), 3.0F),
    Formula(QuadraticBack, Seq(2.0F, 6.0F, -1.0F),
      Seq(2.0F, 6.0F, -1.0F), Seq(-1.0F, 6.0F, 3.0F), 8.0F),
    Formula(QuadraticBackAdjacent, Seq(2.0F, 6.0F, -1.0F),
      Seq(2.0F, 6.0F, -1.0F), Seq(-1.0F, 3.0F, 1.0F), 3.0F),
    Formula(QuadraticExtrapolate, Seq(2.0F, 6.0F, -1.0F),
      Seq(2.0F, 6.0F, -1.0F), Seq(3.0F, -10.0F, 15.0F), 8.0F),
    Formula(QuadraticExtrapolateAdjacent, Seq(2.0F, 6.0F, -1.0F),
      Seq(2.0F, 6.0F, -1.0F), Seq(1.0F, -3.0F, 3.0F), 1.0F),
    Formula(CubicNotAKnot, Seq(1.25F, -2.0F, 3.5F, 4.25F),
      Seq(1.25F, -2.0F, 3.5F, 4.25F),
      Seq(-1.0F, 9.0F, 9.0F, -1.0F), 16.0F),
    Formula(CubicNatural, Seq(1.25F, -2.0F, 3.5F, 4.25F),
      Seq(1.25F, -2.0F, 3.5F, 4.25F),
      Seq(-3.0F, 23.0F, 23.0F, -3.0F), 40.0F),
    Formula(
      CubicAdjacentNotAKnot,
      Seq(-4.0F, 1.25F, 2.5F, -0.75F, 3.0F, 8.5F),
      Seq(1.25F, 2.5F, -0.75F, 3.0F),
      Seq(-1.0F, 4.0F, 4.0F, -1.0F),
      6.0F),
    Formula(
      CubicAdjacentNatural,
      Seq(-4.0F, 1.25F, 2.5F, -0.75F, 3.0F, 8.5F),
      Seq(-4.0F, 1.25F, 2.5F, -0.75F, 3.0F, 8.5F),
      Seq(3.0F, -18.0F, 46.0F, 46.0F, -18.0F, 3.0F),
      62.0F),
    Formula(
      CubicAdjacentTailNotAKnot,
      Seq(-4.0F, 1.25F, 2.5F, -0.75F, 8.5F),
      Seq(1.25F, 2.5F, -0.75F, 8.5F),
      Seq(-4.0F, 15.0F, 10.0F, -1.0F),
      20.0F),
    Formula(
      CubicAdjacentTailNatural,
      Seq(-4.0F, 1.25F, 2.5F, -0.75F, 8.5F),
      Seq(-4.0F, 1.25F, 2.5F, -0.75F, 8.5F),
      Seq(12.0F, -72.0F, 181.0F, 118.0F, -15.0F),
      224.0F))

  private def drive(
      dut: HpezBinary32InterpolationPredictor,
      formula: Formula,
      inactiveOverride: Option[(Int, Float)] = None): Unit = {
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.originalBits.poke(bits(42.25F).U)
    dut.io.in.bits.kind.poke(formula.kind)
    (0 until 6).foreach(index => dut.io.in.bits.operandBits(index).poke(0.U))
    formula.operands.indices.foreach { index =>
      dut.io.in.bits.operandBits(index).poke(bits(formula.operands(index)).U)
    }
    inactiveOverride.foreach { case (index, value) =>
      dut.io.in.bits.operandBits(index).poke(bits(value).U)
    }
    dut.io.in.bits.frameStart.poke(true.B)
    dut.io.in.bits.frameEnd.poke(false.B)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(
      dut: HpezBinary32InterpolationPredictor): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 4096) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 4096, "HPEZ interpolation prediction timed out")
  }

  behavior of "HpezBinary32InterpolationPredictor"

  it should "match every retained HPEZ interpolation formula exactly" in {
    test(new HpezBinary32InterpolationPredictor) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      formulas.foreach { formula =>
        drive(dut, formula)
        waitForResult(dut)
        dut.io.out.bits.originalBits.expect(bits(42.25F).U)
        dut.io.out.bits.predictedBits.expect(bits(ordered(
          formula.values, formula.coefficients, formula.denominator)).U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.status.expect(StreamStatus.Success)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "reject a noncanonical inactive operand lane" in {
    test(new HpezBinary32InterpolationPredictor) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      drive(dut, formulas.head, inactiveOverride = Some((5, 1.0F)))
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.out.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.out.bits.originalBits.expect(0.U)
      dut.io.out.bits.predictedBits.expect(0.U)
    }
  }

  it should "retain prediction and metadata under output backpressure" in {
    val formula = formulas(5)
    val expected = bits(ordered(
      formula.values, formula.coefficients, formula.denominator))
    test(new HpezBinary32InterpolationPredictor) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      drive(dut, formula)
      waitForResult(dut)
      for (_ <- 0 until 7) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.predictedBits.expect(expected.U)
        dut.io.out.bits.originalBits.expect(bits(42.25F).U)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }
}
