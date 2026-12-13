/*
 * ReMoZ | szx | SzxFp32ResidualDecoderSpec
 *
 * - Match independent upstream reconstruction on seeded symbols.
 * - Hold a reconstructed sample under stalls.
 */

package modularhwcomp.families.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Reciprocal and malformed-stream checks for SZx residual reconstruction. */
class SzxFp32ResidualDecoderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32ResidualDecoder"

  private case class Fragment(
      requiredBytes: Int,
      leadingBytes: Int,
      transmittedBytes: Int,
      residualBytes: Long,
      encoderCurrent: Long,
      decoderCurrent: Long,
      reconstructedBits: Long
  )

  private def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL
  private def value(raw: Long): Float =
    java.lang.Float.intBitsToFloat(raw.toInt)

  private def fragment(
      sampleBits: Long,
      medianBits: Long,
      requiredBits: Int,
      encoderPrevious: Long,
      decoderPrevious: Long
  ): Fragment = {
    val deltaBits = bits(value(sampleBits) - value(medianBits))
    val shift = (8 - requiredBits % 8) % 8
    val encoderCurrent = deltaBits >>> shift
    val changed = encoderCurrent ^ encoderPrevious
    val leading =
      if ((changed >>> 8) == 0) 3
      else if ((changed >>> 16) == 0) 2
      else if ((changed >>> 24) == 0) 1
      else 0
    val requiredBytes = (requiredBits + 7) / 8
    val transmitted = requiredBytes - math.min(leading, requiredBytes)
    val start = 4 - requiredBytes
    val encoderBytes = Array.tabulate(4)(index =>
      ((encoderCurrent >>> (8 * index)) & 0xffL).toInt)
    var packed = 0L
    for (index <- 0 until transmitted) {
      packed |= encoderBytes(start + index).toLong << (8 * index)
    }
    // Match upstream decompression exactly: bytes below the active suffix are
    // zero, transmitted bytes overwrite the suffix, and only omitted leading
    // bytes are copied from the previously decoded (not encoded) word.
    val decoderBytes = Array.fill(4)(0)
    for (index <- start until 4) {
      decoderBytes(index) =
        if (index < start + transmitted)
          ((packed >>> (8 * (index - start))) & 0xffL).toInt
        else
          ((decoderPrevious >>> (8 * index)) & 0xffL).toInt
    }
    val decoderCurrent = decoderBytes.zipWithIndex.foldLeft(0L) {
      case (word, (byte, index)) => word | (byte.toLong << (8 * index))
    }
    val restoredDeltaBits = (decoderCurrent << shift) & 0xffffffffL
    val reconstructed =
      bits(value(restoredDeltaBits) + value(medianBits))
    Fragment(requiredBytes, leading, transmitted, packed,
      encoderCurrent, decoderCurrent, reconstructed)
  }

  private def initialize(dut: SzxFp32ResidualDecoder): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
  }

  private def pokeTag(
      dut: SzxFp32ResidualDecoder,
      count: Int,
      config: Boolean
  ): Unit = {
    val tag = if (config) dut.io.cfg.bits.tag else dut.io.in.bits.tag
    tag.frameId.poke(27.U)
    tag.blockIndex.poke(2.U)
    tag.itemCount.poke(count.U)
    tag.lastBlock.poke(true.B)
  }

  private def configure(
      dut: SzxFp32ResidualDecoder,
      count: Int,
      requiredBits: Int,
      medianBits: Long
  ): Unit = {
    pokeTag(dut, count, config = true)
    dut.io.cfg.bits.requiredBits.poke(requiredBits.U)
    dut.io.cfg.bits.storedMedianBits.poke(BigInt(medianBits).U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def offer(
      dut: SzxFp32ResidualDecoder,
      count: Int,
      position: Int,
      item: Fragment
  ): Unit = {
    pokeTag(dut, count, config = false)
    dut.io.in.bits.position.poke(position.U)
    dut.io.in.bits.requiredBytes.poke(item.requiredBytes.U)
    dut.io.in.bits.leadingBytes.poke(item.leadingBytes.U)
    dut.io.in.bits.transmittedBytes.poke(item.transmittedBytes.U)
    dut.io.in.bits.residualBytes.poke(BigInt(item.residualBytes).U)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def awaitOutput(
      dut: SzxFp32ResidualDecoder,
      limit: Int = 100
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "SZx residual decoder timed out")
  }

  it should "match independent upstream reconstruction on seeded symbols" in {
    test(new SzxFp32ResidualDecoder(128)) { dut =>
      initialize(dut)
      val random = new Random(0x535a784445434f44L)
      val count = 36
      val requiredBits = 19
      val median = bits(-23.5f)
      val samples = Vector.fill(count) {
        bits((random.nextFloat() - 0.5f) * 2000.0f)
      }
      configure(dut, count, requiredBits, median)
      var encoderPrevious = 0L
      var decoderPrevious = 0L
      samples.zipWithIndex.foreach { case (sample, position) =>
        val item = fragment(sample, median, requiredBits,
          encoderPrevious, decoderPrevious)
        offer(dut, count, position, item)
        awaitOutput(dut)
        dut.io.out.bits.position.expect(position.U)
        val observed = dut.io.out.bits.storedBits.peek().litValue
        assert(observed == BigInt(item.reconstructedBits),
          s"position=$position sample=0x${sample.toHexString} " +
            s"encoderPrevious=0x${encoderPrevious.toHexString} " +
            s"decoderPrevious=0x${decoderPrevious.toHexString} " +
            s"fragment=$item observed=0x${observed.toString(16)}")
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.status.expect(StreamStatus.Success)
        encoderPrevious = item.encoderCurrent
        decoderPrevious = item.decoderCurrent
        dut.clock.step()
      }
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "hold a reconstructed sample under stalls" in {
    test(new SzxFp32ResidualDecoder(128)) { dut =>
      initialize(dut)
      dut.io.out.ready.poke(false.B)
      val median = bits(4.0f)
      val item = fragment(bits(9.0f), median, 32, 0L, 0L)
      configure(dut, 1, 32, median)
      offer(dut, 1, 0, item)
      awaitOutput(dut)
      val held = dut.io.out.bits.storedBits.peek().litValue
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(held.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject dirty unused residual bytes canonically" in {
    test(new SzxFp32ResidualDecoder(16)) { dut =>
      initialize(dut)
      dut.io.out.ready.poke(false.B)
      configure(dut, 1, 16, bits(0.0f))
      val legal = fragment(bits(1.0f), bits(0.0f), 16, 0L, 0L)
      val dirty = legal.copy(residualBytes =
        legal.residualBytes | 0x01000000L)
      offer(dut, 1, 0, dirty)
      awaitOutput(dut)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.out.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.out.bits.storedBits.expect(0.U)
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      val median = bits(2.0f)
      val recovered = fragment(bits(7.0f), median, 32, 0L, 0L)
      configure(dut, 1, 32, median)
      offer(dut, 1, 0, recovered)
      awaitOutput(dut)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.status.expect(StreamStatus.Success)
      dut.io.out.bits.storedBits.expect(BigInt(bits(7.0f)).U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject unsupported capacities" in {
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32ResidualDecoder(0)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32ResidualDecoder(4097)) { _ => () }
    }
  }
}
