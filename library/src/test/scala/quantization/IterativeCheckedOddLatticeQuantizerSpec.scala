/*
 * ReMoZ | quantization | IterativeCheckedOddLatticeQuantizerSpec
 *
 * - Reject zero, even, and radius-mismatched steps distinctly.
 * - Reject negative delta and reconstruct valid cross-zero requests.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private object CheckedOddLatticeQuantizerOracle {
  val MinimumSigned64: BigInt = -(BigInt(1) << 63)
  val MaximumSigned64: BigInt = (BigInt(1) << 63) - 1
  val MaximumUInt64: BigInt = (BigInt(1) << 64) - 1
  val MaximumRadius: BigInt = (BigInt(1) << 63) - 1

  final case class Result(
      success: Boolean,
      code: BigInt,
      reconstructed: BigInt,
      status: BigInt
  )

  def evaluate(
      value: BigInt,
      base: BigInt,
      radius: BigInt,
      step: BigInt
  ): Result = {
    require(value >= MinimumSigned64 && value <= MaximumSigned64)
    require(base >= MinimumSigned64 && base <= MaximumSigned64)
    require(radius >= 0 && radius <= MaximumRadius)
    require(step >= 0 && step <= MaximumUInt64)

    val configValid = step != 0 && step.testBit(0) && step == 2 * radius + 1
    if (!configValid)
      Result(false, 0, 0, StreamStatus.UnsupportedConfig.litValue)
    else {
      val delta = value - base
      if (delta < 0 || delta > MaximumUInt64)
        Result(false, 0, 0, StreamStatus.MalformedStream.litValue)
      else {
        val quotient = delta / step
        val remainder = delta % step
        val roundUp = remainder > radius
        val code = quotient + (if (roundUp) 1 else 0)
        val product =
          if (roundUp) delta + (step - remainder)
          else delta - remainder
        val reconstructed = base + product
        if (code > MaximumUInt64 || product > MaximumSigned64 ||
            reconstructed < MinimumSigned64 ||
            reconstructed > MaximumSigned64)
          Result(false, 0, 0, StreamStatus.ArithmeticOverflow.litValue)
        else
          Result(true, code, reconstructed, StreamStatus.Success.litValue)
      }
    }
  }
}

class IterativeCheckedOddLatticeQuantizerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "IterativeCheckedOddLatticeQuantizer"

  import CheckedOddLatticeQuantizerOracle._

  private def initialize(dut: IterativeCheckedOddLatticeQuantizer): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.value.poke(0.S)
    dut.io.in.bits.base.poke(0.S)
    dut.io.in.bits.radius.poke(0.U)
    dut.io.in.bits.step.poke(1.U)
    dut.io.out.ready.poke(false.B)
  }

  private def submitAndAwait(
      dut: IterativeCheckedOddLatticeQuantizer,
      value: BigInt,
      base: BigInt,
      radius: BigInt,
      step: BigInt
  ): Result = {
    val expected = evaluate(value, base, radius, step)
    val iterative = step != 0 && step.testBit(0) &&
      step == 2 * radius + 1 && value >= base

    dut.io.out.ready.poke(false.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.value.poke(value.S(64.W))
    dut.io.in.bits.base.poke(base.S(64.W))
    dut.io.in.bits.radius.poke(radius.U(63.W))
    dut.io.in.bits.step.poke(step.U(64.W))
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    if (iterative) {
      for (_ <- 0 until 63) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
    } else {
      dut.io.out.valid.expect(true.B)
    }

    dut.io.out.bits.success.expect(expected.success.B)
    dut.io.out.bits.code.expect(expected.code.U(64.W))
    dut.io.out.bits.reconstructed.expect(expected.reconstructed.S(64.W))
    assert(dut.io.out.bits.status.peek().litValue == expected.status)
    dut.io.in.ready.expect(false.B)
    expected
  }

  private def retire(dut: IterativeCheckedOddLatticeQuantizer): Unit = {
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.valid.expect(false.B)
    dut.io.in.ready.expect(true.B)
    dut.io.out.ready.poke(false.B)
  }

  private def transact(
      dut: IterativeCheckedOddLatticeQuantizer,
      value: BigInt,
      base: BigInt,
      radius: BigInt,
      step: BigInt
  ): Result = {
    val result = submitAndAwait(dut, value, base, radius, step)
    retire(dut)
    result
  }

  it should "reject zero, even, and radius-mismatched steps distinctly" in {
    test(new IterativeCheckedOddLatticeQuantizer) { dut =>
      initialize(dut)
      Seq(
        (BigInt(7), BigInt(0), BigInt(0), BigInt(0)),
        (BigInt(7), BigInt(0), BigInt(1), BigInt(2)),
        (BigInt(7), BigInt(0), BigInt(1), BigInt(5)),
        (BigInt(7), BigInt(0), MaximumRadius, MaximumUInt64 - 2)
      ).foreach { case (value, base, radius, step) =>
        val result = transact(dut, value, base, radius, step)
        assert(!result.success)
        assert(result.status == StreamStatus.UnsupportedConfig.litValue)
      }
    }
  }

  it should "reject negative delta and reconstruct valid cross-zero requests" in {
    test(new IterativeCheckedOddLatticeQuantizer) { dut =>
      initialize(dut)
      val negative = transact(dut, -1, 0, 0, 1)
      assert(!negative.success)
      assert(negative.status == StreamStatus.MalformedStream.litValue)

      Seq(
        (BigInt(1), BigInt(-2), BigInt(1), BigInt(3)),
        (BigInt(-7), BigInt(-10), BigInt(1), BigInt(3)),
        (BigInt(0), MinimumSigned64, MaximumRadius, MaximumUInt64)
      ).foreach { case (value, base, radius, step) =>
        assert(transact(dut, value, base, radius, step) ==
          evaluate(value, base, radius, step))
      }
    }
  }

  it should "round down at radius equality and up immediately above it" in {
    test(new IterativeCheckedOddLatticeQuantizer) { dut =>
      initialize(dut)
      val cases = Seq(
        (BigInt(3), BigInt(0), BigInt(3), BigInt(7)),
        (BigInt(4), BigInt(0), BigInt(3), BigInt(7)),
        (BigInt(-7), BigInt(-10), BigInt(3), BigInt(7)),
        (BigInt(-6), BigInt(-10), BigInt(3), BigInt(7)),
        (BigInt(17), BigInt(17), BigInt(4), BigInt(9))
      )
      cases.foreach { case (value, base, radius, step) =>
        assert(transact(dut, value, base, radius, step) ==
          evaluate(value, base, radius, step))
      }
      assert(evaluate(3, 0, 3, 7).reconstructed == 0)
      assert(evaluate(4, 0, 3, 7).reconstructed == 7)
    }
  }

  it should "reject product-cap and final signed reconstruction overflow" in {
    test(new IterativeCheckedOddLatticeQuantizer) { dut =>
      initialize(dut)
      val cases = Seq(
        (MaximumSigned64, BigInt(0), BigInt(4), BigInt(9)),
        (MaximumSigned64, MinimumSigned64, BigInt(0), BigInt(1)),
        (MaximumSigned64, MaximumSigned64 - 3, BigInt(2), BigInt(5))
      )
      cases.foreach { case (value, base, radius, step) =>
        val result = transact(dut, value, base, radius, step)
        assert(result == evaluate(value, base, radius, step))
        assert(!result.success)
        assert(result.code == 0 && result.reconstructed == 0)
        assert(result.status == StreamStatus.ArithmeticOverflow.litValue)
      }
    }
  }

  it should "hold every result class stable and recover without same-edge turnover" in {
    test(new IterativeCheckedOddLatticeQuantizer) { dut =>
      initialize(dut)
      Seq(
        (BigInt(25), BigInt(-2), BigInt(2), BigInt(5)),
        (BigInt(-1), BigInt(0), BigInt(0), BigInt(1)),
        (BigInt(7), BigInt(0), BigInt(1), BigInt(2)),
        (MaximumSigned64, BigInt(0), BigInt(4), BigInt(9))
      ).foreach { case (value, base, radius, step) =>
        val expected = submitAndAwait(dut, value, base, radius, step)
        for (cycle <- 0 until 5) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.success.expect(expected.success.B)
          dut.io.out.bits.code.expect(expected.code.U)
          dut.io.out.bits.reconstructed.expect(expected.reconstructed.S)
          assert(dut.io.out.bits.status.peek().litValue == expected.status)
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.value.poke(cycle.S)
          dut.io.in.bits.base.poke(0.S)
          dut.io.in.bits.radius.poke(0.U)
          dut.io.in.bits.step.poke(1.U)
          dut.io.in.ready.expect(false.B)
          dut.clock.step()
        }

        dut.io.out.ready.poke(true.B)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
        dut.io.out.valid.expect(false.B)
        dut.io.in.ready.expect(true.B)
        // The held clean request is accepted only on the following edge.
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        for (_ <- 0 until 63) dut.clock.step()
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.out.valid.expect(true.B)
        retire(dut)
      }
    }
  }

  it should "match a BigInt oracle across valid and malformed random domains" in {
    test(new IterativeCheckedOddLatticeQuantizer) { dut =>
      initialize(dut)
      val random = new Random(0x4f444451L)
      val validCases = Vector.fill(384) {
        val value = BigInt(random.nextLong())
        val base = BigInt(random.nextLong())
        val radius = BigInt(31, random)
        val step = radius * 2 + 1
        (value, base, radius, step)
      }
      val badConfigCases = Vector.fill(128) {
        val value = BigInt(random.nextLong())
        val base = BigInt(random.nextLong())
        val radius = BigInt(31, random)
        val validStep = radius * 2 + 1
        val step = if (random.nextBoolean()) BigInt(0) else validStep ^ 1
        (value, base, radius, step)
      }

      (validCases ++ badConfigCases).foreach {
        case (value, base, radius, step) =>
          val actual = transact(dut, value, base, radius, step)
          val expected = evaluate(value, base, radius, step)
          assert(actual == expected,
            s"value=$value base=$base radius=$radius step=$step " +
              s"actual=$actual expected=$expected")
      }
    }
  }
}
