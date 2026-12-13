/*
 * ReMoZ | quantization | IterativeCheckedUnsignedProductToSigned64Spec
 *
 * - Return exact zero and preserve both signed base extremes.
 * - Distinguish the maximum legal product from every one-over case.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private[quantization] object CheckedUnsignedProductToSigned64Oracle {
  val MinimumSigned64: BigInt = -(BigInt(1) << 63)
  val MaximumSigned64: BigInt = (BigInt(1) << 63) - 1
  val MaximumUInt64: BigInt = (BigInt(1) << 64) - 1

  final case class Result(success: Boolean, value: BigInt, status: BigInt)

  def evaluate(base: BigInt, code: BigInt, step: BigInt): Result = {
    require(base >= MinimumSigned64 && base <= MaximumSigned64)
    require(code >= 0 && code <= MaximumUInt64)
    require(step >= 0 && step <= MaximumUInt64)

    if (step == 0)
      Result(success = false, 0, StreamStatus.UnsupportedConfig.litValue)
    else {
      val product = code * step
      val candidate = base + product
      if (product > MaximumSigned64 ||
          candidate < MinimumSigned64 || candidate > MaximumSigned64)
        Result(success = false, 0, StreamStatus.ArithmeticOverflow.litValue)
      else
        Result(success = true, candidate, StreamStatus.Success.litValue)
    }
  }
}

class IterativeCheckedUnsignedProductToSigned64Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "IterativeCheckedUnsignedProductToSigned64"

  import CheckedUnsignedProductToSigned64Oracle._

  private def initialize(
      dut: IterativeCheckedUnsignedProductToSigned64
  ): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.base.poke(0.S)
    dut.io.in.bits.code.poke(0.U)
    dut.io.in.bits.step.poke(1.U)
    dut.io.out.ready.poke(false.B)
  }

  /** Accept one request and wait for its exact fixed-domain latency. */
  private def submitAndAwait(
      dut: IterativeCheckedUnsignedProductToSigned64,
      base: BigInt,
      code: BigInt,
      step: BigInt
  ): Result = {
    val expected = evaluate(base, code, step)
    dut.io.out.ready.poke(false.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.base.poke(base.S(64.W))
    dut.io.in.bits.code.poke(code.U(64.W))
    dut.io.in.bits.step.poke(step.U(64.W))
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    if (step == 0) {
      dut.io.out.valid.expect(true.B)
    } else {
      // The handshake edge reserves the request. Exactly 64 subsequent
      // shift/add edges and one registered final-validation edge are required
      // before the response becomes visible.
      for (_ <- 0 until 64) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
    }

    dut.io.out.bits.success.expect(expected.success.B)
    dut.io.out.bits.value.expect(expected.value.S(64.W))
    assert(dut.io.out.bits.status.peek().litValue == expected.status)
    dut.io.in.ready.expect(false.B)
    expected
  }

  private def retire(
      dut: IterativeCheckedUnsignedProductToSigned64
  ): Unit = {
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.valid.expect(false.B)
    dut.io.in.ready.expect(true.B)
    dut.io.out.ready.poke(false.B)
  }

  private def transact(
      dut: IterativeCheckedUnsignedProductToSigned64,
      base: BigInt,
      code: BigInt,
      step: BigInt
  ): Result = {
    val result = submitAndAwait(dut, base, code, step)
    retire(dut)
    result
  }

  it should "return exact zero and preserve both signed base extremes" in {
    test(new IterativeCheckedUnsignedProductToSigned64) { dut =>
      initialize(dut)
      val cases = Seq(
        (BigInt(0), BigInt(0), BigInt(1)),
        (MinimumSigned64, BigInt(0), MaximumUInt64),
        (MaximumSigned64, BigInt(0), MaximumUInt64),
        (BigInt(-5), BigInt(2), BigInt(3)),
        (MinimumSigned64, MaximumSigned64, BigInt(1))
      )
      cases.foreach { case (base, code, step) =>
        assert(transact(dut, base, code, step) == evaluate(base, code, step))
      }
    }
  }

  it should "distinguish the maximum legal product from every one-over case" in {
    test(new IterativeCheckedUnsignedProductToSigned64) { dut =>
      initialize(dut)
      val oneOver = MaximumSigned64 + 1
      val cases = Seq(
        (BigInt(0), MaximumSigned64, BigInt(1)),
        (BigInt(0), BigInt(1), MaximumSigned64),
        (BigInt(0), oneOver, BigInt(1)),
        (BigInt(0), BigInt(1), oneOver),
        (BigInt(0), MaximumUInt64, BigInt(1)),
        (BigInt(0), BigInt(1) << 63, BigInt(2)),
        (BigInt(0), MaximumUInt64, MaximumUInt64)
      )
      cases.foreach { case (base, code, step) =>
        val actual = transact(dut, base, code, step)
        assert(actual == evaluate(base, code, step))
      }
    }
  }

  it should "check the signed-65 base addition independently of product fit" in {
    test(new IterativeCheckedUnsignedProductToSigned64) { dut =>
      initialize(dut)
      val cases = Seq(
        (BigInt(1), MaximumSigned64, BigInt(1)),
        (MaximumSigned64, BigInt(1), BigInt(1)),
        (MaximumSigned64 - 7, BigInt(7), BigInt(1)),
        (MaximumSigned64 - 7, BigInt(8), BigInt(1)),
        (MinimumSigned64, MaximumSigned64, BigInt(1)),
        (BigInt(-1), MaximumSigned64, BigInt(1))
      )
      cases.foreach { case (base, code, step) =>
        assert(transact(dut, base, code, step) == evaluate(base, code, step))
      }
    }
  }

  it should "classify zero step as UnsupportedConfig and recover without turnover" in {
    test(new IterativeCheckedUnsignedProductToSigned64) { dut =>
      initialize(dut)
      val invalid = submitAndAwait(dut, 77, MaximumUInt64, 0)
      assert(!invalid.success)
      assert(invalid.value == 0)
      assert(invalid.status == StreamStatus.UnsupportedConfig.litValue)

      // A pending result cannot be replaced, even on its retirement cycle.
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.base.poke((-9).S(64.W))
      dut.io.in.bits.code.poke(3.U)
      dut.io.in.bits.step.poke(4.U)
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      // The still-present request is accepted only on the following edge.
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      for (_ <- 0 until 64) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.success.expect(true.B)
      dut.io.out.bits.value.expect(3.S)
      dut.io.out.bits.status.expect(StreamStatus.Success)
    }
  }

  it should "hold success and overflow responses stable under arbitrary stalls" in {
    test(new IterativeCheckedUnsignedProductToSigned64) { dut =>
      initialize(dut)
      Seq(
        (BigInt(-11), BigInt(9), BigInt(7)),
        (BigInt(0), MaximumUInt64, MaximumUInt64)
      ).foreach { case (base, code, step) =>
        val expected = submitAndAwait(dut, base, code, step)
        for (cycle <- 0 until 7) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.success.expect(expected.success.B)
          dut.io.out.bits.value.expect(expected.value.S(64.W))
          assert(dut.io.out.bits.status.peek().litValue == expected.status)
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.base.poke((cycle - 3).S(64.W))
          dut.io.in.bits.code.poke((cycle + 1).U)
          dut.io.in.bits.step.poke((cycle + 2).U)
          dut.io.in.ready.expect(false.B)
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
        retire(dut)
      }
    }
  }

  it should "match a BigInt oracle across legal-biased and full-width random cases" in {
    test(new IterativeCheckedUnsignedProductToSigned64) { dut =>
      initialize(dut)
      val random = new Random(0x50524f44L)
      val fullWidth = Vector.fill(256) {
        val base = BigInt(random.nextLong())
        val code = BigInt(64, random)
        val step = BigInt(64, random) | 1
        (base, code, step)
      }
      val legalBiased = Vector.fill(256) {
        val base = BigInt(random.nextLong())
        val code = BigInt(31, random)
        val step = BigInt(31, random) + 1
        (base, code, step)
      }

      (fullWidth ++ legalBiased).foreach { case (base, code, step) =>
        val actual = transact(dut, base, code, step)
        val expected = evaluate(base, code, step)
        assert(actual == expected,
          s"base=$base code=$code step=$step actual=$actual expected=$expected")
      }
    }
  }
}
