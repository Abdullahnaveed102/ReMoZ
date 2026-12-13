/*
 * ReMoZ | sz3 | Sz3Binary32InterpolationPredictorSpec
 *
 * - Implement every frozen visit formula and preserve direct bits.
 * - Match an independent sequential binary32 oracle.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{StreamStatus, Sz3InterpolationKind}
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private object Sz3Binary32PredictorOracle {
  def float(bits: Long): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)
  def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL
  def isNaN(bits: Long): Boolean =
    (bits & 0x7f800000L) == 0x7f800000L &&
      (bits & 0x007fffffL) != 0L

  def predict(
      kind: Sz3InterpolationKind.Type,
      first: Long,
      second: Long
  ): Long = {
    val a = float(first)
    val b = float(second)
    if (kind == Sz3InterpolationKind.Zero) bits(0.0f)
    else if (kind == Sz3InterpolationKind.CopyLeft) first & 0xffffffffL
    else if (kind == Sz3InterpolationKind.Linear) bits((a + b) * 0.5f)
    else bits((-0.5f * a) + (1.5f * b))
  }
}

class Sz3Binary32InterpolationPredictorSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3Binary32InterpolationPredictor"

  private def bits(value: Float): Long =
    Sz3Binary32PredictorOracle.bits(value)

  private def offer(
      dut: Sz3Binary32InterpolationPredictor,
      kind: Sz3InterpolationKind.Type,
      original: Long,
      first: Long,
      second: Long,
      frameStart: Boolean = false,
      frameEnd: Boolean = false
  ): Unit = {
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.originalBits.poke(original.U)
    dut.io.in.bits.firstBits.poke(first.U)
    dut.io.in.bits.secondBits.poke(second.U)
    dut.io.in.bits.kind.poke(kind)
    dut.io.in.bits.frameStart.poke(frameStart.B)
    dut.io.in.bits.frameEnd.poke(frameEnd.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def awaitResult(
      dut: Sz3Binary32InterpolationPredictor,
      maxCycles: Int = 100
  ): (Long, Int, Boolean, Int, Boolean, Boolean, Long) = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < maxCycles) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maxCycles)
    (
      dut.io.out.bits.predictedBits.peek().litValue.longValue,
      dut.io.out.bits.arithmeticExceptionFlags.peek().litValue.toInt,
      dut.io.out.bits.isValid.peek().litToBoolean,
      dut.io.out.bits.status.peek().litValue.toInt,
      dut.io.out.bits.frameStart.peek().litToBoolean,
      dut.io.out.bits.frameEnd.peek().litToBoolean,
      dut.io.out.bits.originalBits.peek().litValue.longValue
    )
  }

  private def expectStoredWord(expected: Long, observed: Long): Unit = {
    if (Sz3Binary32PredictorOracle.isNaN(expected)) {
      assert(Sz3Binary32PredictorOracle.isNaN(observed))
      assert((observed & 0x00400000L) != 0)
    } else {
      assert(observed == expected,
        f"expected=0x$expected%08x observed=0x$observed%08x")
    }
  }

  it should "implement every frozen visit formula and preserve direct bits" in {
    test(new Sz3Binary32InterpolationPredictor) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val cases = Seq(
        (Sz3InterpolationKind.Zero, bits(91.0f), 0L, 0L, true, false),
        (Sz3InterpolationKind.CopyLeft, bits(7.0f), 0x80000000L, 0L,
          false, false),
        (Sz3InterpolationKind.Linear, bits(8.0f), bits(1.0f), bits(4.0f),
          false, false),
        (Sz3InterpolationKind.LinearExtrapolate, bits(9.0f), bits(10.0f),
          bits(3.0f), false, true)
      )
      cases.foreach { case (kind, original, first, second, start, end) =>
        offer(dut, kind, original, first, second, start, end)
        val result = awaitResult(dut)
        expectStoredWord(
          Sz3Binary32PredictorOracle.predict(kind, first, second),
          result._1
        )
        assert(result._3)
        assert(result._4 == StreamStatus.Success.litValue.toInt)
        assert(result._5 == start)
        assert(result._6 == end)
        assert(result._7 == original)
        dut.clock.step()
      }
    }
  }

  it should "match an independent sequential binary32 oracle" in {
    test(new Sz3Binary32InterpolationPredictor) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0x533342333250L)
      for (index <- 0 until 1200) {
        val kind = if (random.nextBoolean()) {
          Sz3InterpolationKind.Linear
        } else {
          Sz3InterpolationKind.LinearExtrapolate
        }
        var first = random.nextInt().toLong & 0xffffffffL
        var second = random.nextInt().toLong & 0xffffffffL
        if (((first >>> 23) & 0xffL) == 0xffL) first = bits(1.25f)
        if (((second >>> 23) & 0xffL) == 0xffL) second = bits(-3.5f)
        val original = random.nextInt().toLong & 0xffffffffL
        offer(dut, kind, original, first, second,
          frameStart = index == 0, frameEnd = index == 1199)
        val result = awaitResult(dut)
        expectStoredWord(
          Sz3Binary32PredictorOracle.predict(kind, first, second),
          result._1
        )
        assert(result._3)
        assert(result._4 == StreamStatus.Success.litValue.toInt)
        dut.clock.step()
      }
    }
  }

  it should "canonicalize malformed direct-visit requests" in {
    test(new Sz3Binary32InterpolationPredictor) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      offer(dut, Sz3InterpolationKind.Zero, bits(1.0f), 0L, 0L,
        frameStart = false)
      val zero = awaitResult(dut)
      assert(zero._1 == 0L)
      assert(!zero._3)
      assert(zero._4 == StreamStatus.ProtocolViolation.litValue.toInt)
      assert(!zero._5 && !zero._6 && zero._7 == 0L)
      dut.clock.step()

      offer(dut, Sz3InterpolationKind.CopyLeft, bits(1.0f), bits(2.0f),
        bits(3.0f))
      val copy = awaitResult(dut)
      assert(copy._1 == 0L)
      assert(!copy._3)
      assert(copy._4 == StreamStatus.ProtocolViolation.litValue.toInt)
    }
  }

  it should "retain the complete result while backpressured" in {
    test(new Sz3Binary32InterpolationPredictor) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      offer(
        dut,
        Sz3InterpolationKind.LinearExtrapolate,
        bits(123.0f),
        bits(-7.25f),
        bits(19.75f),
        frameStart = true,
        frameEnd = true
      )
      val first = awaitResult(dut)
      for (_ <- 0 until 20) {
        dut.io.out.valid.expect(true.B)
        val retained = awaitResult(dut)
        assert(retained == first)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "report arithmetic exception flags without turning them into protocol errors" in {
    test(new Sz3Binary32InterpolationPredictor) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      offer(
        dut,
        Sz3InterpolationKind.Linear,
        0x7fc12345L,
        0x7f800000L,
        0xff800000L
      )
      val result = awaitResult(dut)
      assert(result._3)
      assert(result._4 == StreamStatus.Success.litValue.toInt)
      assert(Sz3Binary32PredictorOracle.isNaN(result._1))
      assert((result._2 & 0x10) != 0)
    }
  }
}
