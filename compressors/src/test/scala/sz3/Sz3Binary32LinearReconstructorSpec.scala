/*
 * ReMoZ | sz3 | Sz3Binary32LinearReconstructorSpec
 *
 * - Reconstruct representative indices and preserve every raw stored bit.
 * - Match an independent stage-rounded oracle over randomized legal records.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private object Sz3Binary32ReconstructorOracle {
  def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL
  def float(bits: Long): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)
  def apply(index: Int, predicted: Long, rawBits: Long, bound: Long): Long = {
    if (index == 0) rawBits & 0xffffffffL
    else {
      val coefficient = 2 * (index - 32768)
      val displacement = coefficient.toFloat * float(bound)
      bits(float(predicted) + displacement)
    }
  }
}

class Sz3Binary32LinearReconstructorSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3Binary32LinearReconstructor"

  private def bits(value: Float): Long =
    Sz3Binary32ReconstructorOracle.bits(value)

  private def configure(
      dut: Sz3Binary32LinearReconstructor,
      bound: Long,
      frameId: Int = 11
  ): Unit = {
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.errorBoundBits.poke(bound.U)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def offer(
      dut: Sz3Binary32LinearReconstructor,
      index: Int,
      predicted: Long,
      rawBits: Long,
      frameStart: Boolean = true,
      frameEnd: Boolean = true,
      valid: Boolean = true,
      status: StreamStatus.Type = StreamStatus.Success
  ): Unit = {
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.quantIndex.poke(index.U)
    dut.io.in.bits.predictedBits.poke(predicted.U)
    dut.io.in.bits.unpredictableBits.poke(rawBits.U)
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
      dut: Sz3Binary32LinearReconstructor,
      maxCycles: Int = 100
  ): (Long, Boolean, Int, Boolean, Boolean) = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < maxCycles) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maxCycles, "reconstructor result timed out")
    (
      dut.io.out.bits.reconstructedBits.peek().litValue.longValue,
      dut.io.out.bits.isValid.peek().litToBoolean,
      dut.io.out.bits.status.peek().litValue.toInt,
      dut.io.out.bits.frameStart.peek().litToBoolean,
      dut.io.out.bits.frameEnd.peek().litToBoolean
    )
  }

  private def transact(
      dut: Sz3Binary32LinearReconstructor,
      index: Int,
      predicted: Long,
      rawBits: Long,
      bound: Long
  ): Unit = {
    configure(dut, bound)
    offer(dut, index, predicted, rawBits)
    val observed = awaitResult(dut)
    val expected =
      Sz3Binary32ReconstructorOracle(index, predicted, rawBits, bound)
    assert(observed._1 == expected)
    assert(observed._2)
    assert(observed._3 == StreamStatus.Success.litValue.toInt)
    assert(observed._4 && observed._5)
    dut.clock.step()
  }

  it should "reconstruct representative indices and preserve every raw stored bit" in {
    test(new Sz3Binary32LinearReconstructor) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      Seq(
        (32768, bits(10.0f), 0L, bits(0.5f)),
        (32770, bits(10.0f), 0L, bits(0.5f)),
        (32766, bits(-10.0f), 0L, bits(0.25f)),
        (65535, bits(1.0f), 0L, bits(0.125f)),
        (1, bits(-1.0f), 0L, bits(0.125f)),
        (0, 0L, 0x7fc12345L, bits(1.0f)),
        (0, 0L, 0xff800000L, bits(1.0f)),
        (0, 0L, 0x80000000L, bits(1.0f)),
        (0, 0L, 0x00000001L, bits(1.0f))
      ).foreach { case (index, predicted, raw, bound) =>
        transact(dut, index, predicted, raw, bound)
      }
    }
  }

  it should "match an independent stage-rounded oracle over randomized legal records" in {
    test(new Sz3Binary32LinearReconstructor) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0x53335245434f4eL)
      val bounds = Vector(0.125f, 0.5f, 1.0f, 32.0f).map(bits)
      for (_ <- 0 until 300) {
        val index = 30000 + random.nextInt(5537)
        val predicted = bits((random.nextFloat() - 0.5f) * 10000.0f)
        transact(dut, index, predicted, 0L,
          bounds(random.nextInt(bounds.size)))
      }
    }
  }

  it should "reject bad configuration and malformed predictable records" in {
    test(new Sz3Binary32LinearReconstructor) { dut =>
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
      offer(dut, 32769, bits(1.0f), 1L)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      val malformed = awaitResult(dut)
      assert(!malformed._2)
      assert(malformed._3 == StreamStatus.MalformedStream.litValue.toInt)
      assert(malformed._1 == 0L && !malformed._4 && !malformed._5)
      dut.clock.step()

      configure(dut, bits(1.0f))
      offer(dut, 32769, bits(1.0f), 0L, valid = false,
        status = StreamStatus.LengthMismatch)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.LengthMismatch)
      val invalid = awaitResult(dut)
      assert(!invalid._2)
      assert(invalid._3 == StreamStatus.LengthMismatch.litValue.toInt)
    }
  }

  it should "preserve frame order and freeze a result under output backpressure" in {
    test(new Sz3Binary32LinearReconstructor) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      val bound = bits(0.5f)
      configure(dut, bound)
      offer(dut, 32770, bits(10.0f), 0L,
        frameStart = true, frameEnd = false)
      val first = awaitResult(dut)
      assert(first._1 == Sz3Binary32ReconstructorOracle(
        32770, bits(10.0f), 0L, bound))
      assert(first._4 && !first._5)
      for (_ <- 0 until 16) {
        assert(awaitResult(dut) == first)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      offer(dut, 0, 0L, 0x7fc0beefL,
        frameStart = false, frameEnd = true)
      val second = awaitResult(dut)
      assert(second._1 == 0x7fc0beefL)
      assert(!second._4 && second._5)
    }
  }
}
