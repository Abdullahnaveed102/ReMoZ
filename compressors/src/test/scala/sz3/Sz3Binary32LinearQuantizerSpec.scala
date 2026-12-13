/*
 * ReMoZ | sz3 | Sz3Binary32LinearQuantizerSpec
 *
 * - Match representative predictable, range-fallback, and raw-special cases.
 * - Match an independent profile oracle over randomized finite inputs.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private object Sz3Binary32QuantizerOracle {
  final case class Result(index: Int, reconstructed: Long, raw: Boolean)

  def float(bits: Long): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)
  def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL
  def finite(bits: Long): Boolean =
    ((bits >>> 23) & 0xffL) != 0xffL
  private def exponent(bits: Long): Int = ((bits >>> 23) & 0xffL).toInt
  private def magnitude(bits: Long): BigInt = {
    val exp = exponent(bits)
    val fraction = BigInt(bits & 0x7fffffL)
    if (exp == 0) fraction
    else ((BigInt(1) << 23) | fraction) << (exp - 1)
  }
  private def signedValue(bits: Long): BigInt = {
    val mag = magnitude(bits)
    if ((bits & 0x80000000L) != 0) -mag else mag
  }
  private def within(original: Long, candidate: Long, bound: Long): Boolean =
    (signedValue(original) - signedValue(candidate)).abs <= magnitude(bound)

  def apply(original: Long, predicted: Long, errorBound: Long): Result = {
    def raw = Result(0, original & 0xffffffffL, raw = true)
    if (!finite(original) || !finite(predicted)) return raw
    val differenceBits = bits(float(original) - float(predicted))
    if (!finite(differenceBits)) return raw
    val quotientBits = bits(
      Math.abs(float(differenceBits)) / float(errorBound)
    )
    if (!finite(quotientBits)) return raw
    val quotient = float(quotientBits)
    if (quotient < 0.0f || quotient >= 131072.0f) return raw
    val rawIndex = quotient.toLong + 1L
    if (rawIndex >= 65536L) return raw
    val half = rawIndex >> 1
    val negative = (differenceBits & 0x80000000L) != 0
    val index = if (negative) 32768 - half.toInt else 32768 + half.toInt
    val signedDoubleHalf = if (negative) -2L * half else 2L * half
    val displacementBits = bits(signedDoubleHalf.toFloat * float(errorBound))
    if (!finite(displacementBits)) return raw
    val candidate = bits(float(predicted) + float(displacementBits))
    if (!finite(candidate) || !within(original, candidate, errorBound)) raw
    else Result(index, candidate, raw = false)
  }
}

class Sz3Binary32LinearQuantizerSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3Binary32LinearQuantizer"

  private def bits(value: Float): Long = Sz3Binary32QuantizerOracle.bits(value)

  private def configure(
      dut: Sz3Binary32LinearQuantizer,
      bound: Long,
      frameId: Int = 7
  ): Unit = {
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.errorBoundBits.poke(bound.U)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def offer(
      dut: Sz3Binary32LinearQuantizer,
      original: Long,
      predicted: Long,
      frameStart: Boolean = true,
      frameEnd: Boolean = true,
      valid: Boolean = true,
      status: StreamStatus.Type = StreamStatus.Success
  ): Unit = {
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.originalBits.poke(original.U)
    dut.io.in.bits.predictedBits.poke(predicted.U)
    dut.io.in.bits.arithmeticExceptionFlags.poke(0.U)
    dut.io.in.bits.isValid.poke(valid.B)
    dut.io.in.bits.status.poke(status)
    dut.io.in.bits.frameStart.poke(frameStart.B)
    dut.io.in.bits.frameEnd.poke(frameEnd.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def awaitResult(
      dut: Sz3Binary32LinearQuantizer,
      maxCycles: Int = 200
  ): (Int, Long, Boolean, Long, Boolean, Int, Boolean, Boolean) = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < maxCycles) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maxCycles, "quantizer result timed out")
    (
      dut.io.out.bits.quantIndex.peek().litValue.toInt,
      dut.io.out.bits.reconstructedBits.peek().litValue.longValue,
      dut.io.out.bits.unpredictable.peek().litToBoolean,
      dut.io.out.bits.unpredictableBits.peek().litValue.longValue,
      dut.io.out.bits.isValid.peek().litToBoolean,
      dut.io.out.bits.status.peek().litValue.toInt,
      dut.io.out.bits.frameStart.peek().litToBoolean,
      dut.io.out.bits.frameEnd.peek().litToBoolean
    )
  }

  private def transact(
      dut: Sz3Binary32LinearQuantizer,
      original: Long,
      predicted: Long,
      bound: Long
  ): Unit = {
    configure(dut, bound)
    offer(dut, original, predicted)
    val observed = awaitResult(dut)
    val expected = Sz3Binary32QuantizerOracle(original, predicted, bound)
    assert(observed._1 == expected.index)
    assert(observed._2 == expected.reconstructed)
    assert(observed._3 == expected.raw)
    assert(observed._4 == (if (expected.raw) original else 0L))
    assert(observed._5)
    assert(observed._6 == StreamStatus.Success.litValue.toInt)
    assert(observed._7 && observed._8)
    dut.clock.step()
  }

  it should "match representative predictable, range-fallback, and raw-special cases" in {
    test(new Sz3Binary32LinearQuantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      Seq(
        (bits(10.0f), bits(10.0f), bits(1.0f)),
        (bits(12.25f), bits(10.0f), bits(0.5f)),
        (bits(-12.25f), bits(-10.0f), bits(0.5f)),
        (bits(1.0e20f), bits(0.0f), bits(1.0f)),
        (0x7fc12345L, bits(1.0f), bits(0.25f)),
        (0x7f800000L, bits(1.0f), bits(0.25f)),
        (0x00000001L, 0x00000000L, 0x00000001L)
      ).foreach { case (original, predicted, bound) =>
        transact(dut, original, predicted, bound)
      }
    }
  }

  it should "match an independent profile oracle over randomized finite inputs" in {
    test(new Sz3Binary32LinearQuantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0x53335155414e54L)
      val bounds = Vector(0.125f, 1.0f, 10.0f, 1000.0f).map(bits)
      for (_ <- 0 until 300) {
        var original = random.nextInt().toLong & 0xffffffffL
        var predicted = random.nextInt().toLong & 0xffffffffL
        if (!Sz3Binary32QuantizerOracle.finite(original)) original = bits(2.0f)
        if (!Sz3Binary32QuantizerOracle.finite(predicted)) predicted = bits(-3.0f)
        transact(dut, original, predicted, bounds(random.nextInt(bounds.size)))
      }
    }
  }

  it should "reject invalid configuration and malformed prediction records" in {
    test(new Sz3Binary32LinearQuantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.errorBoundBits.poke(0.U)
      dut.io.cfg.ready.expect(true.B)
      dut.io.cfgError.valid.expect(true.B)
      dut.io.cfgError.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.ready.expect(false.B)

      configure(dut, bits(1.0f))
      offer(dut, bits(1.0f), bits(1.0f), valid = false,
        status = StreamStatus.MalformedStream)
      val result = awaitResult(dut)
      assert(!result._5)
      assert(result._6 == StreamStatus.MalformedStream.litValue.toInt)
      assert(result._1 == 0 && result._2 == 0 && result._4 == 0)
      dut.clock.step()

      configure(dut, bits(1.0f))
      offer(dut, bits(1.0f), bits(1.0f), valid = false,
        status = StreamStatus.Success)
      val canonicalMalformed = awaitResult(dut)
      assert(!canonicalMalformed._5)
      assert(canonicalMalformed._6 == StreamStatus.MalformedStream.litValue.toInt)
    }
  }

  it should "freeze a completed result under output backpressure" in {
    test(new Sz3Binary32LinearQuantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      configure(dut, bits(0.5f))
      offer(dut, bits(12.25f), bits(10.0f))
      val first = awaitResult(dut)
      for (_ <- 0 until 20) {
        assert(awaitResult(dut) == first)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }
}
