/*
 * ReMoZ | shared / signedvarint | SignedVarIntCodecSpec
 *
 * - Match an independent canonical byte oracle under stalls.
 * - Round-trip signed extremes through the connected hardware pair.
 */

package modularhwcomp.pipelines.signedvarint

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand, pokeSampleBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Independent canonical signed-VarInt model used only by this test. */
private object SignedVarIntGolden {
  def zigZag(value: BigInt, bits: Int): BigInt = {
    val mask = (BigInt(1) << bits) - 1
    val stored = value & mask
    val signExtended = if (stored.testBit(bits - 1)) stored | (BigInt(1) << bits) else stored
    val codeBits = bits + 1
    val codeMask = (BigInt(1) << codeBits) - 1
    val shifted = (signExtended << 1) & codeMask
    val signMask = if (signExtended.testBit(codeBits - 1)) codeMask else BigInt(0)
    shifted ^ signMask
  }

  def uleb(value: BigInt): Vector[Int] = {
    val bytes = ArrayBuffer.empty[Int]
    var remaining = value
    do {
      val payload = (remaining & 0x7f).toInt
      remaining = remaining >> 7
      bytes += (payload | (if (remaining != 0) 0x80 else 0))
    } while (remaining != 0)
    bytes.toVector
  }

  def compress(samples: Seq[BigInt], bits: Int): Vector[Int] =
    samples.toVector.flatMap(value => uleb(zigZag(value, bits)))

  def pack(bytes: Seq[Int], busBytes: Int): Vector[(BigInt, Int, Boolean, Boolean)] =
    bytes.grouped(busBytes).toVector.zipWithIndex.map { case (chunk, index) =>
      val data = chunk.zipWithIndex.foldLeft(BigInt(0)) {
        case (acc, (byte, lane)) => acc | (BigInt(byte & 0xff) << (8 * lane))
      }
      (data, chunk.size, index == 0, index == (bytes.size - 1) / busBytes)
    }
}

class SignedVarIntCodecSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "held-out SignedVarInt composition"

  private val samples = Seq[BigInt](
    BigInt(Int.MinValue), -100000, -129, -128, -1, 0, 1, 127, 128,
    100000, BigInt(Int.MaxValue))

  it should "match an independent canonical byte oracle under stalls" in {
    test(new SignedVarIntCompressor(32, 4, 960)) { dut =>
      val expected = SignedVarIntGolden.compress(samples, 32)
      val observed = ArrayBuffer.empty[Int]
      val random = new Random(0x51a9ed)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 61, samples.size, samples.size, 32, signed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < expected.size && cycles < 10000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, signedBits(samples(sendIndex), 32),
            sendIndex == 0, sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count) observed += ((data >> (8 * lane)) & 0xff).toInt
        }
        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(sendIndex == samples.size)
      assert(observed.toVector == expected)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(samples.size.U)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
    }
  }

  it should "round-trip signed extremes through the connected hardware pair" in {
    test(new SignedVarIntRoundTrip(32, 4)) { dut =>
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0x713d0)

      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)

      pokeCommand(dut.io.compressorCfg.bits, 62, samples.size, samples.size, 32, signed = true)
      pokeCommand(dut.io.decompressorCfg.bits, 62, 0, samples.size, 32, signed = true)
      dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
      dut.io.compressorCfg.valid.poke(true.B)
      dut.io.decompressorCfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < samples.size && cycles < 20000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, signedBits(samples(sendIndex), 32),
            sendIndex == 0, sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) observed += dut.io.out.bits.samples(0).peek().litValue
        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(observed.toVector == samples.map(signedBits(_, 32)).toVector)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.compressorResult.valid.peek().litToBoolean ||
             !dut.io.decompressorResult.valid.peek().litToBoolean) dut.clock.step()
      dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
    }
  }

  it should "reject a noncanonical code-33 value instead of truncating it" in {
    test(new SignedVarIntDecompressor(32, 4, 961)) { dut =>
      // ZigZag inverse of 2^32 is +2^31, which does not fit SInt32. Its ULEB
      // representation is canonical for UInt33 but invalid at this glue edge.
      val bytes = SignedVarIntGolden.uleb(BigInt(1) << 32)
      val beats = SignedVarIntGolden.pack(bytes, 4)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 63, bytes.size, 1, 32, signed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      beats.foreach { case (data, count, start, end) =>
        pokeByteBeat(dut.io.in.bits, data, count, start, end)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.ArithmeticOverflow)
    }
  }

  it should "reject an unsigned command and complete an empty signed frame" in {
    test(new SignedVarIntCompressor(32, 4, 960)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      pokeCommand(dut.io.cfg.bits, 64, 1, 1, 32, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)

      pokeCommand(dut.io.cfg.bits, 65, 0, 0, 32, signed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputBytes(0).expect(0.U)
    }
  }
}
