/*
 * ReMoZ | szx | SzxFp32BlockStatisticsStageSpec
 *
 * - Match directed upstream range-radius-median operations.
 * - Match a seeded independent binary32 oracle.
 */

package modularhwcomp.families.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private object SzxFp32StatisticsOracle {
  def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)
  def value(raw: BigInt): Float =
    java.lang.Float.intBitsToFloat(raw.toInt)

  def derive(minBits: BigInt, maxBits: BigInt): (BigInt, BigInt) = {
    val minimum = value(minBits)
    val maximum = value(maxBits)
    val radius = (maximum - minimum) * 0.5f
    val median = minimum + radius
    bits(radius) -> bits(median)
  }
}

/** Verifies the exact three-operation upstream FP32 statistics sequence. */
class SzxFp32BlockStatisticsStageSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32BlockStatisticsStage"

  private def bits(value: Float): BigInt =
    SzxFp32StatisticsOracle.bits(value)

  private def offer(
      dut: SzxFp32BlockStatisticsStage,
      minimum: BigInt,
      maximum: BigInt,
      samples: Vector[BigInt] = Vector(bits(-2.0f), bits(7.0f)),
      itemCount: Int = 2
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(91.U)
    dut.io.in.bits.tag.blockIndex.poke(12.U)
    dut.io.in.bits.tag.itemCount.poke(itemCount.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    for (lane <- 0 until dut.maxBlockSize) {
      dut.io.in.bits.samples(lane).poke(
        (if (lane < samples.size) samples(lane) else BigInt(0)).U)
    }
    dut.io.in.bits.min.poke(minimum.U)
    dut.io.in.bits.max.poke(maximum.U)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def awaitResult(
      dut: SzxFp32BlockStatisticsStage,
      maxCycles: Int = 512
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < maxCycles) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maxCycles, "SZx FP32 statistics stage timed out")
  }

  private def expectSuccess(
      dut: SzxFp32BlockStatisticsStage,
      minimum: BigInt,
      maximum: BigInt
  ): Unit = {
    val (radius, median) =
      SzxFp32StatisticsOracle.derive(minimum, maximum)
    awaitResult(dut)
    dut.io.out.bits.isValid.expect(true.B)
    dut.io.out.bits.status.expect(StreamStatus.Success)
    dut.io.out.bits.minBits.expect(minimum.U)
    dut.io.out.bits.maxBits.expect(maximum.U)
    dut.io.out.bits.radiusBits.expect(radius.U)
    dut.io.out.bits.medianBits.expect(median.U)
    dut.io.out.bits.tag.frameId.expect(91.U)
    dut.io.out.bits.tag.blockIndex.expect(12.U)
    dut.io.out.bits.tag.itemCount.expect(2.U)
    dut.io.out.bits.tag.lastBlock.expect(true.B)
  }

  it should "match directed upstream range-radius-median operations" in {
    val cases = Vector(
      -2.0f -> 7.0f,
      1.0f -> 1.0f,
      -0.0f -> 0.0f,
      java.lang.Float.MIN_VALUE -> java.lang.Float.MIN_NORMAL,
      -1024.25f -> -2.5f,
      16777216.0f -> 16777220.0f
    )
    test(new SzxFp32BlockStatisticsStage(maxBlockSize = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      cases.foreach { case (minimum, maximum) =>
        val minBits = bits(minimum)
        val maxBits = bits(maximum)
        offer(dut, minBits, maxBits)
        expectSuccess(dut, minBits, maxBits)
        dut.clock.step()
      }
    }
  }

  it should "match a seeded independent binary32 oracle" in {
    test(new SzxFp32BlockStatisticsStage(maxBlockSize = 4)) { dut =>
      val random = new Random(0x535a785f46503332L)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      var checked = 0
      while (checked < 80) {
        val a = (random.nextFloat() - 0.5f) * 1.0e20f
        val b = (random.nextFloat() - 0.5f) * 1.0e20f
        val minimum = math.min(a, b).toFloat
        val maximum = math.max(a, b).toFloat
        val minBits = bits(minimum)
        val maxBits = bits(maximum)
        val (radius, median) =
          SzxFp32StatisticsOracle.derive(minBits, maxBits)
        if (java.lang.Float.isFinite(
              SzxFp32StatisticsOracle.value(radius)) &&
            java.lang.Float.isFinite(
              SzxFp32StatisticsOracle.value(median))) {
          offer(dut, minBits, maxBits)
          expectSuccess(dut, minBits, maxBits)
          dut.clock.step()
          checked += 1
        }
      }
    }
  }

  it should "retain a complete successful record under backpressure" in {
    test(new SzxFp32BlockStatisticsStage(maxBlockSize = 4)) { dut =>
      val samples = Vector(bits(-4.0f), bits(2.0f), bits(5.0f))
      dut.io.out.ready.poke(false.B)
      offer(
        dut, bits(-4.0f), bits(5.0f), samples,
        itemCount = samples.size)
      awaitResult(dut)
      dut.io.out.bits.isValid.expect(true.B)
      val radius = dut.io.out.bits.radiusBits.peek().litValue
      val median = dut.io.out.bits.medianBits.peek().litValue
      dut.clock.step(9)
      dut.io.out.valid.expect(true.B)
      assert(dut.io.out.bits.radiusBits.peek().litValue == radius)
      assert(dut.io.out.bits.medianBits.peek().litValue == median)
      samples.zipWithIndex.foreach { case (sample, lane) =>
        dut.io.out.bits.samples(lane).expect(sample.U)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "return canonical failures for malformed or overflowing bounds" in {
    val cases = Vector(
      (bits(2.0f), bits(-2.0f), StreamStatus.ProtocolViolation),
      (BigInt("7f800000", 16), bits(2.0f),
        StreamStatus.ProtocolViolation),
      (bits(-java.lang.Float.MAX_VALUE), bits(java.lang.Float.MAX_VALUE),
        StreamStatus.ArithmeticOverflow)
    )
    cases.foreach { case (minimum, maximum, expectedStatus) =>
      test(new SzxFp32BlockStatisticsStage(maxBlockSize = 4)) { dut =>
        dut.io.out.ready.poke(false.B)
        offer(dut, minimum, maximum)
        awaitResult(dut)
        dut.io.out.bits.isValid.expect(false.B)
        dut.io.out.bits.status.expect(expectedStatus)
        dut.io.out.bits.samples.foreach(_.expect(0.U))
        dut.io.out.bits.minBits.expect(0.U)
        dut.io.out.bits.maxBits.expect(0.U)
        dut.io.out.bits.radiusBits.expect(0.U)
        dut.io.out.bits.medianBits.expect(0.U)
        dut.io.out.bits.arithmeticExceptionFlags.expect(0.U)
      }
    }
  }

  it should "reject a nonpositive block capacity" in {
    assertThrows[IllegalArgumentException] {
      new SzxFp32BlockStatisticsStage(0)
    }
  }
}
