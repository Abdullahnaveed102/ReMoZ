/*
 * ReMoZ | spm | SparseMapSimpleIntCodecSpec
 *
 * - Match the independent raw/sparse byte model under stalls.
 * - Decode independent bytes through arbitrary input and output stalls.
 */

package modularhwcomp.pipelines.sparsemap

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand, pokeSampleBeat}
import modularhwcomp.testutil.SparseMapGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

class SparseMapRoundTripHarness(
    sampleBits: Int = 16,
    maxBlockSize: Int = 8,
    busBytes: Int = 4
) extends Module {
  val io = IO(new Bundle {
    val compressorCfg = Flipped(Decoupled(new SparseMapCodecConfig(maxBlockSize)))
    val decompressorCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  val compressor = Module(
    new SparseMapSimpleIntCompressor(sampleBits, maxBlockSize, busBytes))
  val decompressor = Module(
    new SparseMapSimpleIntDecompressor(sampleBits, maxBlockSize, busBytes))
  compressor.io.cfg <> io.compressorCfg
  decompressor.io.cfg <> io.decompressorCfg
  compressor.io.in <> io.in
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

/** Byte-exact and end-to-end verification of the first non-reference codec. */
class SparseMapSimpleIntCodecSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SparseMapSimpleInt codec"

  private def pokeSparseConfig(
      cfg: SparseMapCodecConfig,
      frameId: Int,
      count: Int,
      blockSize: Int,
      signed: Boolean = false
  ): Unit = {
    pokeCommand(cfg.frame, frameId, count, count, elementBits = 16, signed = signed)
    cfg.blockSize.poke(blockSize.U)
  }

  it should "match the independent raw/sparse byte model under stalls" in {
    test(new SparseMapSimpleIntCompressor(
      sampleBits = 16, maxBlockSize = 8, outBytes = 4)) { dut =>
      val samples = Seq[BigInt](
        0, 7, 0, 8,
        1, 2, 3, 4,
        0, 0, 0
      )
      val expected = SparseMapGolden.compress(samples, 16, blockSize = 4)
      val observed = ArrayBuffer.empty[Int]
      val random = new Random(0x5a4e)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeSparseConfig(dut.io.cfg.bits, 41, samples.size, blockSize = 4)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 10000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count) {
            observed += ((data >> (8 * lane)) & 0xff).toInt
          }
        }
        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }
      assert(cycles < 10000)
      assert(sendIndex == samples.size)
      assert(observed.toSeq == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(samples.size.U)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "decode independent bytes through arbitrary input and output stalls" in {
    test(new SparseMapSimpleIntDecompressor(
      sampleBits = 16, maxBlockSize = 8, inBytes = 4)) { dut =>
      val samples = Seq[BigInt](0, 7, 0, 8, 1, 2, 3, 4, 0, 0, 65535)
      val bytes = SparseMapGolden.compress(samples, 16, blockSize = 4)
      val beats = bytes.grouped(4).toSeq
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0xdec05e)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 42, bytes.size, samples.size,
        elementBits = 16, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var beatIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 15000) {
        if (!holding && beatIndex < beats.size && random.nextBoolean()) holding = true
        if (holding) {
          val beat = beats(beatIndex)
          val data = beat.zipWithIndex.foldLeft(BigInt(0)) {
            case (packed, (value, lane)) => packed | (BigInt(value) << (8 * lane))
          }
          pokeByteBeat(dut.io.in.bits, data, beat.size,
            start = beatIndex == 0, end = beatIndex == beats.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.clock.step()
        if (inFire) {
          beatIndex += 1
          holding = false
        }
        cycles += 1
      }
      assert(cycles < 15000)
      assert(beatIndex == beats.size)
      assert(observed.toSeq == samples)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(bytes.size.U)
      dut.io.result.bits.outputItems(0).expect(samples.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "round-trip biased random signed bit patterns with partial blocks" in {
    test(new SparseMapRoundTripHarness(
      sampleBits = 16, maxBlockSize = 8, busBytes = 4)) { dut =>
      val random = new Random(0x51a7)
      val samples = Seq.fill(53) {
        if (random.nextInt(10) < 6) BigInt(0)
        else BigInt(random.nextInt(1 << 16))
      }
      val observed = ArrayBuffer.empty[BigInt]

      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)
      pokeSparseConfig(dut.io.compressorCfg.bits, 43, samples.size,
        blockSize = 7, signed = true)
      pokeCommand(dut.io.decompressorCfg.bits, 43, 0, samples.size,
        elementBits = 16, signed = true)
      dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
      dut.io.compressorCfg.valid.poke(true.B)
      dut.io.decompressorCfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < samples.size && cycles < 30000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }
      assert(cycles < 30000)
      assert(observed.toSeq == samples)

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.compressorResult.valid.peek().litToBoolean ||
             !dut.io.decompressorResult.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.compressorResult.bits.blockCount.expect(8.U)
      dut.io.decompressorResult.bits.blockCount.expect(8.U)
    }
  }

  it should "handle an empty frame and reject malformed bitmap padding" in {
    test(new SparseMapSimpleIntDecompressor(
      sampleBits = 16, maxBlockSize = 8, inBytes = 4)) { dut =>
      def run(bytes: Seq[Int], frameId: Int, sourceItems: Int): Unit = {
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        pokeCommand(dut.io.cfg.bits, frameId, bytes.size, sourceItems,
          elementBits = 16, signed = false)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        bytes.grouped(4).toSeq.zipWithIndex.foreach { case (beat, index) =>
          val data = beat.zipWithIndex.foldLeft(BigInt(0)) {
            case (packed, (value, lane)) => packed | (BigInt(value) << (8 * lane))
          }
          pokeByteBeat(dut.io.in.bits, data, beat.size,
            start = index == 0, end = index == (bytes.size + 3) / 4 - 1)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
        while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      }

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      val empty = SparseMapGolden.compress(Seq.empty, 16, blockSize = 8)
      run(empty, frameId = 44, sourceItems = 0)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputItems(0).expect(0.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)

      val malformed = SparseMapGolden.header(16, 8, 3) ++ Seq(1, 3, 0x80)
      run(malformed, frameId = 45, sourceItems = 3)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }
}
