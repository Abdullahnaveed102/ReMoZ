/*
 * ReMoZ | prediction | FloatingSequentialBlockMinMaxSpec
 *
 * - Match ordinary binary32 comparisons and retain first signed-zero ties.
 * - Match an independent seeded binary32 scan over partial blocks.
 */

package modularhwcomp.statistics

import chisel3._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Locks numeric order, upstream-style zero ties, stalls, and domain rejection. */
class FloatingSequentialBlockMinMaxSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FloatingSequentialBlockMinMax"

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)

  private def drive(
      dut: FloatingSequentialBlockMinMax,
      values: Vector[BigInt]
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(17.U)
    dut.io.in.bits.tag.blockIndex.poke(5.U)
    dut.io.in.bits.tag.itemCount.poke(values.size.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    for (lane <- 0 until dut.maxBlockSize) {
      dut.io.in.bits.samples(lane).poke(
        (if (lane < values.size) values(lane) else BigInt(0)).U)
    }
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(
      dut: FloatingSequentialBlockMinMax,
      limit: Int = 256
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "floating min/max did not produce a result")
  }

  it should "match ordinary binary32 comparisons and retain first signed-zero ties" in {
    test(new FloatingSequentialBlockMinMax(
      ScalarFormat.binary32, maxBlockSize = 8)) { dut =>
      val values = Vector(
        bits(+0.0f),
        bits(-0.0f),
        bits(9.5f),
        bits(-3.25f),
        BigInt("00000001", 16),
        BigInt("80000001", 16)
      )
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      drive(dut, values)
      waitForResult(dut)

      dut.io.out.bits.minBits.expect(bits(-3.25f).U)
      dut.io.out.bits.maxBits.expect(bits(9.5f).U)
      dut.io.out.bits.tag.frameId.expect(17.U)
      dut.io.out.bits.tag.blockIndex.expect(5.U)
      dut.io.out.bits.tag.itemCount.expect(values.size.U)
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      val heldMin = dut.io.out.bits.minBits.peek().litValue
      val heldMax = dut.io.out.bits.maxBits.peek().litValue
      dut.clock.step(5)
      dut.io.out.valid.expect(true.B)
      assert(dut.io.out.bits.minBits.peek().litValue == heldMin)
      assert(dut.io.out.bits.maxBits.peek().litValue == heldMax)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }

    Seq(
      Vector(bits(+0.0f), bits(-0.0f)) -> bits(+0.0f),
      Vector(bits(-0.0f), bits(+0.0f)) -> bits(-0.0f)
    ).foreach { case (values, firstZero) =>
      test(new FloatingSequentialBlockMinMax(
        ScalarFormat.binary32, maxBlockSize = 2)) { dut =>
        dut.io.out.ready.poke(false.B)
        drive(dut, values)
        waitForResult(dut)
        dut.io.out.bits.minBits.expect(firstZero.U)
        dut.io.out.bits.maxBits.expect(firstZero.U)
      }
    }
  }

  it should "match an independent seeded binary32 scan over partial blocks" in {
    test(new FloatingSequentialBlockMinMax(
      ScalarFormat.binary32, maxBlockSize = 32)) { dut =>
      val random = new Random(0x535a7832L)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      for (_ <- 0 until 40) {
        val count = 1 + random.nextInt(32)
        val values = Vector.fill(count) {
          var raw = random.nextInt()
          while (((raw >>> 23) & 0xff) == 0xff) raw = random.nextInt()
          BigInt(raw.toLong & 0xffffffffL)
        }
        var minimum = java.lang.Float.intBitsToFloat(values.head.toInt)
        var maximum = minimum
        var minimumBits = values.head
        var maximumBits = values.head
        values.tail.foreach { raw =>
          val value = java.lang.Float.intBitsToFloat(raw.toInt)
          if (minimum > value) {
            minimum = value
            minimumBits = raw
          } else if (maximum < value) {
            maximum = value
            maximumBits = raw
          }
        }

        drive(dut, values)
        waitForResult(dut)
        dut.io.out.bits.minBits.expect(minimumBits.U)
        dut.io.out.bits.maxBits.expect(maximumBits.U)
        dut.io.out.bits.tag.itemCount.expect(count.U)
        dut.clock.step()
      }
    }
  }

  it should "support binary16 and bfloat16 stored layouts" in {
    val cases = Vector(
      ScalarFormat.binary16 -> Vector[BigInt](
        0x3c00, 0xc100, 0x0001, 0x7bff, 0x8000),
      ScalarFormat.BFloat16 -> Vector[BigInt](
        0x3f80, 0xc020, 0x0001, 0x7f7f, 0x8000)
    )
    cases.foreach { case (format, values) =>
      test(new FloatingSequentialBlockMinMax(format, maxBlockSize = 8)) { dut =>
        dut.io.out.ready.poke(false.B)
        drive(dut, values)
        waitForResult(dut)
        dut.io.out.bits.minBits.expect(values(1).U)
        dut.io.out.bits.maxBits.expect(values(3).U)
      }
    }
  }

  it should "reject infinity or NaN without publishing a data record" in {
    Seq(BigInt("7f800000", 16), BigInt("7fc12345", 16)).foreach { invalid =>
      test(new FloatingSequentialBlockMinMax(
        ScalarFormat.binary32, maxBlockSize = 4)) { dut =>
        dut.io.out.ready.poke(true.B)
        drive(dut, Vector(bits(1.0f), invalid, bits(-2.0f)))
        var sawError = false
        var cycles = 0
        while (!sawError && cycles < 16) {
          sawError = dut.io.error.valid.peek().litToBoolean
          if (!sawError) dut.clock.step()
          cycles += 1
        }
        assert(sawError)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
        dut.io.in.ready.expect(true.B)
      }
    }
  }

  it should "reject unsupported formats and invalid capacities at elaboration" in {
    assertThrows[IllegalArgumentException] {
      new FloatingSequentialBlockMinMax(ScalarFormat.binary64, 8)
    }
    assertThrows[IllegalArgumentException] {
      new FloatingSequentialBlockMinMax(ScalarFormat.UInt(32), 8)
    }
    assertThrows[IllegalArgumentException] {
      new FloatingSequentialBlockMinMax(ScalarFormat.binary32, 0)
    }
  }
}
