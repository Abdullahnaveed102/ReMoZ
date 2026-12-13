/*
 * ReMoZ | szx | SzxUInt32ProfileSpec
 *
 * - Match the independent UInt32 format model byte-for-byte.
 * - Reconstruct independent UInt32 model bytes within the configured bound.
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{
  pokeByteBeat,
  pokeCommand,
  pokeSampleBeat,
  pokeSzxConfig
}
import modularhwcomp.testutil.SzxSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Publication-profile evidence for the parameterized UInt32 SZx pair.
  *
  * These checks use the existing width-parameterized compressor and inverse:
  * no UInt32-specific codec body is introduced. The forward path is compared
  * byte-for-byte with the independent format model, the inverse consumes those
  * model bytes, and the connected pair is checked against the model's bounded
  * reconstruction under independent stream stalls.
  */
class SzxUInt32ProfileSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the UInt32 SZx profile"

  private val samples = Vector(
    BigInt("00000000", 16),
    BigInt("ffffffff", 16),
    BigInt("80000000", 16),
    BigInt("7fffffff", 16),
    BigInt("fffffffe", 16),
    BigInt("00000001", 16),
    BigInt("12345678", 16),
    BigInt("12345679", 16),
    BigInt("abcdef01", 16),
    BigInt("abcdef11", 16),
    BigInt("00010000", 16)
  )
  private val blockSize = 4
  private val step = BigInt(17)

  it should "match the independent UInt32 format model byte-for-byte" in {
    test(new SzxSimpleIntCompressor(
      sampleBits = 32,
      maxBlockSize = 8,
      outBytes = 4
    )) { dut =>
      val expected = SzxSimpleIntGolden.compress(
        samples, elementBits = 32, blockSize = blockSize, quantStep = step)
      val observed = ArrayBuffer.empty[Int]

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeSzxConfig(
        dut.io.cfg.bits, frameId = 81, sourceItems = samples.size,
        elementBits = 32, blockSize = blockSize, quantStep = step)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var inputIndex = 0
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 30000) {
        if (inputIndex < samples.size) {
          pokeSampleBeat(
            dut.io.in.bits,
            samples(inputIndex),
            start = inputIndex == 0,
            end = inputIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)

        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count)
            observed += ((data >> (8 * lane)) & 0xff).toInt
        }
        dut.clock.step()
        if (inputFire) inputIndex += 1
        cycles += 1
      }

      assert(cycles < 30000, "UInt32 compressor timed out")
      assert(inputIndex == samples.size)
      assert(observed.toVector == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(samples.size.U)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "reconstruct independent UInt32 model bytes within the configured bound" in {
    test(new SzxSimpleIntDecompressor(
      sampleBits = 32,
      maxBlockSize = 8,
      inBytes = 4
    )) { dut =>
      val bytes = SzxSimpleIntGolden.compress(
        samples, elementBits = 32, blockSize = blockSize, quantStep = step)
      val expected = SzxSimpleIntGolden.reconstruct(
        samples, elementBits = 32, blockSize = blockSize, quantStep = step)
      val beats = bytes.grouped(4).toVector
      val observed = ArrayBuffer.empty[BigInt]

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(
        dut.io.cfg.bits, frameId = 82, inputItems = bytes.size,
        sourceItems = samples.size, elementBits = 32, signed = false)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var beatIndex = 0
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 30000) {
        if (beatIndex < beats.size) {
          val beat = beats(beatIndex)
          val data = beat.zipWithIndex.foldLeft(BigInt(0)) {
            case (packed, (value, lane)) =>
              packed | (BigInt(value) << (8 * lane))
          }
          pokeByteBeat(
            dut.io.in.bits,
            data,
            beat.size,
            start = beatIndex == 0,
            end = beatIndex == beats.size - 1)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)

        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean)
          observed += dut.io.out.bits.samples(0).peek().litValue
        dut.clock.step()
        if (inputFire) beatIndex += 1
        cycles += 1
      }

      assert(cycles < 30000, "UInt32 inverse timed out")
      assert(beatIndex == beats.size)
      assert(observed.toVector == expected)
      samples.zip(observed).foreach { case (source, decoded) =>
        assert((source - decoded).abs <= step / 2)
      }
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(bytes.size.U)
      dut.io.result.bits.outputItems(0).expect(samples.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "compose the UInt32 pair under independent source and sink stalls" in {
    test(new SzxSimpleIntRoundTripHarness(
      sampleBits = 32,
      maxBlockSize = 8,
      busBytes = 4
    )) { dut =>
      val expected = SzxSimpleIntGolden.reconstruct(
        samples, elementBits = 32, blockSize = blockSize, quantStep = step)
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0x325a58L)

      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)

      while (!dut.io.compressorCfg.ready.peek().litToBoolean ||
          !dut.io.decompressorCfg.ready.peek().litToBoolean) dut.clock.step()
      pokeSzxConfig(
        dut.io.compressorCfg.bits, frameId = 83, sourceItems = samples.size,
        elementBits = 32, blockSize = blockSize, quantStep = step)
      pokeCommand(
        dut.io.decompressorCfg.bits, frameId = 83, inputItems = 0,
        sourceItems = samples.size, elementBits = 32, signed = false)
      dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
      dut.io.compressorCfg.valid.poke(true.B)
      dut.io.decompressorCfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)

      var inputIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < samples.size && cycles < 40000) {
        if (!holding && inputIndex < samples.size && random.nextInt(3) != 0)
          holding = true
        if (holding) {
          pokeSampleBeat(
            dut.io.in.bits,
            samples(inputIndex),
            start = inputIndex == 0,
            end = inputIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)

        dut.io.out.ready.poke((random.nextInt(4) != 0).B)
        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outputFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outputFire)
          observed += dut.io.out.bits.samples(0).peek().litValue

        dut.clock.step()
        if (inputFire) {
          inputIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 40000, "UInt32 connected pair timed out")
      assert(inputIndex == samples.size)
      assert(observed.toVector == expected)
      samples.zip(observed).foreach { case (source, decoded) =>
        assert((source - decoded).abs <= step / 2)
      }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.compressorResult.valid.peek().litToBoolean ||
          !dut.io.decompressorResult.valid.peek().litToBoolean) dut.clock.step()
      dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.compressorResult.bits.blockCount.expect(3.U)
      dut.io.decompressorResult.bits.blockCount.expect(3.U)
    }
  }
}
