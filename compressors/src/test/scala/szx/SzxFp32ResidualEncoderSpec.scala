/*
 * ReMoZ | szx | SzxFp32ResidualEncoderSpec
 *
 * - Match seeded upstream truncation and leading-byte reuse.
 * - Hold a complete symbol under output backpressure.
 */

package modularhwcomp.families.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Checks SZx delta truncation and leading-byte reuse against an independent model. */
class SzxFp32ResidualEncoderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32ResidualEncoder"

  private case class Expected(
      requiredBytes: Int,
      leadingBytes: Int,
      transmittedBytes: Int,
      deltaBits: Long,
      truncatedWord: Long
  )

  private def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL
  private def value(raw: Long): Float =
    java.lang.Float.intBitsToFloat(raw.toInt)

  private def expected(
      sampleBits: Long,
      medianBits: Long,
      requiredBits: Int,
      previous: Long
  ): Expected = {
    val deltaBits = bits(value(sampleBits) - value(medianBits))
    val rightShift = (8 - requiredBits % 8) % 8
    val truncated = deltaBits >>> rightShift
    val changed = truncated ^ previous
    val leading =
      if ((changed >>> 8) == 0) 3
      else if ((changed >>> 16) == 0) 2
      else if ((changed >>> 24) == 0) 1
      else 0
    val requiredBytes = (requiredBits + 7) / 8
    val transmitted = requiredBytes - math.min(leading, requiredBytes)
    Expected(requiredBytes, leading, transmitted, deltaBits, truncated)
  }

  private def initialize(dut: SzxFp32ResidualEncoder): Unit = {
    dut.io.abort.poke(false.B)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
  }

  private def pokeTag(
      dut: SzxFp32ResidualEncoder,
      frameId: Int,
      count: Int,
      last: Boolean,
      config: Boolean
  ): Unit = {
    val tag = if (config) dut.io.cfg.bits.tag else dut.io.in.bits.tag
    tag.frameId.poke(frameId.U)
    tag.blockIndex.poke(5.U)
    tag.itemCount.poke(count.U)
    tag.lastBlock.poke(last.B)
  }

  private def configure(
      dut: SzxFp32ResidualEncoder,
      count: Int,
      requiredBits: Int,
      medianBits: Long
  ): Unit = {
    pokeTag(dut, 19, count, last = true, config = true)
    dut.io.cfg.bits.requiredBits.poke(requiredBits.U)
    dut.io.cfg.bits.storedMedianBits.poke(BigInt(medianBits).U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def offer(
      dut: SzxFp32ResidualEncoder,
      position: Int,
      count: Int,
      sampleBits: Long,
      frameId: Int = 19
  ): Unit = {
    pokeTag(dut, frameId, count, last = true, config = false)
    dut.io.in.bits.position.poke(position.U)
    dut.io.in.bits.storedBits.poke(BigInt(sampleBits).U)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def awaitOutput(
      dut: SzxFp32ResidualEncoder,
      limit: Int = 100
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "SZx residual encoder timed out")
  }

  it should "match seeded upstream truncation and leading-byte reuse" in {
    test(new SzxFp32ResidualEncoder(128)) { dut =>
      initialize(dut)
      val random = new Random(0x535a785245534944L)
      val count = 32
      val requiredBits = 19
      val medianBits = bits(17.25f)
      val samples = Vector.fill(count) {
        bits((random.nextFloat() - 0.5f) * 1000.0f)
      }
      configure(dut, count, requiredBits, medianBits)
      var previous = 0L
      samples.zipWithIndex.foreach { case (sample, position) =>
        val model = expected(sample, medianBits, requiredBits, previous)
        offer(dut, position, count, sample)
        awaitOutput(dut)
        dut.io.out.bits.position.expect(position.U)
        dut.io.out.bits.requiredBytes.expect(model.requiredBytes.U)
        dut.io.out.bits.leadingBytes.expect(model.leadingBytes.U)
        dut.io.out.bits.transmittedBytes.expect(model.transmittedBytes.U)
        dut.io.out.bits.deltaBits.expect(BigInt(model.deltaBits).U)
        dut.io.out.bits.truncatedWord.expect(BigInt(model.truncatedWord).U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.status.expect(StreamStatus.Success)
        previous = model.truncatedWord
        dut.clock.step()
      }
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "hold a complete symbol under output backpressure" in {
    test(new SzxFp32ResidualEncoder(128)) { dut =>
      initialize(dut)
      dut.io.out.ready.poke(false.B)
      val median = bits(-2.0f)
      val sample = bits(9.0f)
      configure(dut, 1, 32, median)
      val model = expected(sample, median, 32, 0L)
      offer(dut, 0, 1, sample)
      awaitOutput(dut)
      dut.io.out.bits.truncatedWord.expect(BigInt(model.truncatedWord).U)
      val held = dut.io.out.bits.truncatedWord.peek().litValue
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.truncatedWord.expect(held.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject malformed configuration and mismatched replay order" in {
    test(new SzxFp32ResidualEncoder(16)) { dut =>
      initialize(dut)
      pokeTag(dut, 19, 2, last = true, config = true)
      dut.io.cfg.bits.requiredBits.poke(8.U)
      dut.io.cfg.bits.storedMedianBits.poke(bits(0.0f).U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfgError.valid.expect(true.B)
      dut.io.cfg.valid.poke(false.B)

      configure(dut, 2, 16, bits(0.0f))
      dut.io.out.ready.poke(false.B)
      offer(dut, 1, 2, bits(1.0f))
      awaitOutput(dut)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.out.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.out.bits.position.expect(0.U)
    }
  }

  it should "abort an in-flight operation and accept a clean next block" in {
    test(new SzxFp32ResidualEncoder(16)) { dut =>
      initialize(dut)
      configure(dut, 2, 24, bits(2.0f))
      offer(dut, 0, 2, bits(3.0f))
      // The symbol may be in arithmetic or retained-result state; cancellation
      // must win in either case and must not leak the old transaction.
      dut.io.abort.poke(true.B)
      dut.clock.step()
      dut.io.abort.poke(false.B)
      dut.io.out.valid.expect(false.B)
      var drainCycles = 0
      while (!dut.io.cfg.ready.peek().litToBoolean && drainCycles < 100) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        drainCycles += 1
      }
      assert(drainCycles < 100, "aborted arithmetic did not drain")

      configure(dut, 1, 32, bits(-1.0f))
      val model = expected(bits(4.0f), bits(-1.0f), 32, 0L)
      offer(dut, 0, 1, bits(4.0f))
      awaitOutput(dut)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.status.expect(StreamStatus.Success)
      dut.io.out.bits.truncatedWord.expect(BigInt(model.truncatedWord).U)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject unsupported capacities" in {
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32ResidualEncoder(0)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32ResidualEncoder(4097)) { _ => () }
    }
  }
}
