/*
 * ReMoZ | szx | SzxFp32BlockStatisticsSpineSpec
 *
 * - Match the exact upstream operation sequence on directed blocks.
 * - Match seeded finite binary32 blocks and hold output under stalls.
 */

package modularhwcomp.families.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** End-to-end check of generic min/max into compact SZx radius and median. */
class SzxFp32BlockStatisticsSpineSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32BlockStatisticsSpine"

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)
  private def value(raw: BigInt): Float =
    java.lang.Float.intBitsToFloat(raw.toInt)

  private def upstream(values: Vector[BigInt]):
      (BigInt, BigInt, BigInt, BigInt) = {
    var minValue = value(values.head)
    var maxValue = minValue
    var minBits = values.head
    var maxBits = values.head
    values.tail.foreach { raw =>
      val item = value(raw)
      if (minValue > item) {
        minValue = item
        minBits = raw
      } else if (maxValue < item) {
        maxValue = item
        maxBits = raw
      }
    }
    val radius = (maxValue - minValue) * 0.5f
    val median = minValue + radius
    (minBits, maxBits, bits(radius), bits(median))
  }

  private def offer(
      dut: SzxFp32BlockStatisticsSpine,
      values: Vector[BigInt]
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(33.U)
    dut.io.in.bits.tag.blockIndex.poke(7.U)
    dut.io.in.bits.tag.itemCount.poke(values.size.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    for (lane <- 0 until dut.maxBlockSize) {
      dut.io.in.bits.samples(lane).poke(
        (if (lane < values.size) values(lane) else BigInt(0)).U)
    }
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def awaitOutput(
      dut: SzxFp32BlockStatisticsSpine,
      limit: Int = 1000
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "compact SZx statistics spine timed out")
  }

  it should "match the exact upstream operation sequence on directed blocks" in {
    val cases = Vector(
      Vector(bits(4.0f)),
      Vector(bits(+0.0f), bits(-0.0f), bits(1.0f)),
      Vector(bits(-9.0f), bits(2.5f), bits(11.0f), bits(-1.0f)),
      Vector(BigInt("00000001", 16), BigInt("00800000", 16))
    )
    test(new SzxFp32BlockStatisticsSpine(maxBlockSize = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      cases.foreach { values =>
        val expected = upstream(values)
        offer(dut, values)
        awaitOutput(dut)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.status.expect(StreamStatus.Success)
        dut.io.out.bits.minBits.expect(expected._1.U)
        dut.io.out.bits.maxBits.expect(expected._2.U)
        dut.io.out.bits.radiusBits.expect(expected._3.U)
        dut.io.out.bits.medianBits.expect(expected._4.U)
        dut.io.out.bits.tag.frameId.expect(33.U)
        dut.io.out.bits.tag.blockIndex.expect(7.U)
        dut.io.out.bits.tag.itemCount.expect(values.size.U)
        dut.io.out.bits.tag.lastBlock.expect(true.B)
        dut.clock.step()
      }
    }
  }

  it should "match seeded finite binary32 blocks and hold output under stalls" in {
    test(new SzxFp32BlockStatisticsSpine(maxBlockSize = 16)) { dut =>
      val random = new Random(0x535a785350494e45L)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      for (_ <- 0 until 30) {
        val count = 1 + random.nextInt(16)
        val values = Vector.fill(count) {
          bits((random.nextFloat() - 0.5f) * 1.0e12f)
        }
        val expected = upstream(values)
        offer(dut, values)
        awaitOutput(dut)
        dut.io.out.bits.minBits.expect(expected._1.U)
        dut.io.out.bits.maxBits.expect(expected._2.U)
        dut.io.out.bits.radiusBits.expect(expected._3.U)
        dut.io.out.bits.medianBits.expect(expected._4.U)
        val heldMin = dut.io.out.bits.minBits.peek().litValue
        val heldMax = dut.io.out.bits.maxBits.peek().litValue
        val heldRadius = dut.io.out.bits.radiusBits.peek().litValue
        val heldMedian = dut.io.out.bits.medianBits.peek().litValue
        dut.clock.step(3)
        dut.io.out.bits.minBits.expect(heldMin.U)
        dut.io.out.bits.maxBits.expect(heldMax.U)
        dut.io.out.bits.radiusBits.expect(heldRadius.U)
        dut.io.out.bits.medianBits.expect(heldMedian.U)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }

  it should "reject a non-finite source before family arithmetic" in {
    test(new SzxFp32BlockStatisticsSpine(maxBlockSize = 4)) { dut =>
      dut.io.out.ready.poke(true.B)
      offer(dut, Vector(bits(1.0f), BigInt("7fc00001", 16)))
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
    }
  }
}
