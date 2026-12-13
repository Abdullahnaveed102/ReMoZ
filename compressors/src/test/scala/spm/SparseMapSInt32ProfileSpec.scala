/*
 * ReMoZ | spm | SparseMapSInt32ProfileSpec
 *
 * - Match the independent signed SPM1 format model byte-for-byte.
 * - Decode independent signed SPM1 bytes exactly.
 */

package modularhwcomp.pipelines.sparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{SparseMapCodecConfig, StreamStatus}
import modularhwcomp.testutil.ProtocolTestUtils.{
  pokeByteBeat,
  pokeCommand,
  pokeSampleBeat
}
import modularhwcomp.testutil.SparseMapGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Release-profile evidence for the parameterized signed 32-bit Sparse Map pair.
  *
  * The samples are two's-complement stored bit patterns, so exact reconstruction
  * preserves negative values without introducing signed arithmetic in the sparse
  * selector. Independent model bytes prove the SPM1 header and payload format;
  * the connected test proves the complete compressor/inverse protocol under
  * independently stalled source and sink streams.
  */
class SparseMapSInt32ProfileSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the SInt32 Sparse Map profile"

  private val samples = Vector(
    BigInt("00000000", 16),
    BigInt("ffffffff", 16),
    BigInt("00000000", 16),
    BigInt("80000000", 16),
    BigInt("7fffffff", 16),
    BigInt("fffffffe", 16),
    BigInt("00000001", 16),
    BigInt("00000000", 16),
    BigInt("89abcdef", 16),
    BigInt("fedcba98", 16),
    BigInt("00000000", 16)
  )
  private val blockSize = 4

  private def configureCompressor(
      cfg: SparseMapCodecConfig,
      frameId: Int
  ): Unit = {
    pokeCommand(
      cfg.frame,
      frameId,
      samples.size,
      samples.size,
      elementBits = 32,
      signed = true)
    cfg.blockSize.poke(blockSize.U)
  }

  it should "match the independent signed SPM1 format model byte-for-byte" in {
    test(new SparseMapSimpleIntCompressor(
      sampleBits = 32,
      maxBlockSize = 8,
      outBytes = 4
    )) { dut =>
      val expected = SparseMapGolden.compress(
        samples,
        elementBits = 32,
        blockSize = blockSize,
        signed = true)
      val observed = ArrayBuffer.empty[Int]
      val random = new Random(0x53504d31L)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      configureCompressor(dut.io.cfg.bits, frameId = 91)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var inputIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 30000) {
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
        if (outputFire) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count)
            observed += ((data >> (8 * lane)) & 0xff).toInt
        }

        dut.clock.step()
        if (inputFire) {
          inputIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 30000, "SInt32 compressor timed out")
      assert(inputIndex == samples.size)
      assert(observed.toVector == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(samples.size.U)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "decode independent signed SPM1 bytes exactly" in {
    test(new SparseMapSimpleIntDecompressor(
      sampleBits = 32,
      maxBlockSize = 8,
      inBytes = 4
    )) { dut =>
      val bytes = SparseMapGolden.compress(
        samples,
        elementBits = 32,
        blockSize = blockSize,
        signed = true)
      val beats = bytes.grouped(4).toVector
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0x53494e54L)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(
        dut.io.cfg.bits,
        frameId = 92,
        inputItems = bytes.size,
        sourceItems = samples.size,
        elementBits = 32,
        signed = true)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var beatIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 30000) {
        if (!holding && beatIndex < beats.size && random.nextInt(3) != 0)
          holding = true
        if (holding) {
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

        dut.io.out.ready.poke((random.nextInt(4) != 0).B)
        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outputFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outputFire)
          observed += dut.io.out.bits.samples(0).peek().litValue

        dut.clock.step()
        if (inputFire) {
          beatIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 30000, "SInt32 inverse timed out")
      assert(beatIndex == beats.size)
      assert(observed.toVector == samples)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(bytes.size.U)
      dut.io.result.bits.outputItems(0).expect(samples.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "compose the signed 32-bit pair under independent stalls" in {
    test(new SparseMapRoundTripHarness(
      sampleBits = 32,
      maxBlockSize = 8,
      busBytes = 4
    )) { dut =>
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0x3332504dL)

      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)

      while (!dut.io.compressorCfg.ready.peek().litToBoolean ||
          !dut.io.decompressorCfg.ready.peek().litToBoolean) dut.clock.step()
      configureCompressor(dut.io.compressorCfg.bits, frameId = 93)
      pokeCommand(
        dut.io.decompressorCfg.bits,
        frameId = 93,
        inputItems = 0,
        sourceItems = samples.size,
        elementBits = 32,
        signed = true)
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

      assert(cycles < 40000, "SInt32 connected pair timed out")
      assert(inputIndex == samples.size)
      assert(observed.toVector == samples)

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
