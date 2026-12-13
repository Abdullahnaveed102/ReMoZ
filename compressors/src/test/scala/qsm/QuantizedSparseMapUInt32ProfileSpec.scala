/*
 * ReMoZ | qsm | QuantizedSparseMapUInt32ProfileSpec
 *
 * - Match all three UInt32 QSM1 block modes byte-for-byte.
 * - Decode independent UInt32 QSM1 bytes within the error bound.
 */

package modularhwcomp.pipelines.quantizedsparsemap

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.{
  pokeByteBeat,
  pokeCommand,
  pokeSampleBeat
}
import modularhwcomp.testutil.QuantizedSparseMapGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Direct composition of the existing parameterized QSM1 pair. */
class QuantizedSparseMapUInt32Harness extends Module {
  val io = IO(new Bundle {
    val compressorCfg = Flipped(Decoupled(
      new QuantizedSparseMapCodecConfig(8)))
    val decompressorCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  private val compressor = Module(new QuantizedSparseMapSimpleIntCompressor(
    sampleBits = 32,
    maxBlockSize = 8,
    outBytes = 4,
    parallelLanes = 4
  ))
  private val decompressor = Module(new QuantizedSparseMapSimpleIntDecompressor(
    sampleBits = 32,
    maxBlockSize = 8,
    inBytes = 4,
    parallelLanes = 4
  ))

  compressor.io.cfg <> io.compressorCfg
  compressor.io.in <> io.in
  decompressor.io.cfg <> io.decompressorCfg
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

/**
  * Publication-profile evidence for the unsigned 32-bit QSM1 pair.
  *
  * The frame deliberately selects dense, sparse, and raw blocks. The forward
  * path is checked byte-for-byte against the independent QSM1 model, the
  * inverse consumes model bytes, and the connected pair is checked under
  * independent stalls against the absolute-error contract.
  */
class QuantizedSparseMapUInt32ProfileSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the UInt32 QSM1 profile"

  private val samples = Vector(
    BigInt(0), BigInt(1), BigInt(34), BigInt(35),
    BigInt(0), BigInt(0), BigInt(0), BigInt("f0000000", 16),
    BigInt("12345678", 16), BigInt("9abcdef0", 16),
    BigInt("01020304", 16), BigInt("ffffffff", 16)
  )
  private val blockSize = 4
  private val errorBound = 1

  private def configure(
      cfg: QuantizedSparseMapCodecConfig,
      frameId: Int
  ): Unit = {
    pokeCommand(
      cfg.frame,
      frameId,
      samples.size,
      samples.size,
      elementBits = 32,
      signed = false)
    cfg.blockSize.poke(blockSize.U)
    cfg.errorBound.poke(errorBound.U)
  }

  it should "match all three UInt32 QSM1 block modes byte-for-byte" in {
    test(new QuantizedSparseMapSimpleIntCompressor(
      sampleBits = 32,
      maxBlockSize = 8,
      outBytes = 4,
      parallelLanes = 4
    )) { dut =>
      val encoded = QuantizedSparseMapGolden.compressWithStatistics(
        samples,
        elementBits = 32,
        blockSize = blockSize,
        errorBound = errorBound)
      assert(encoded.statistics.rawBlocks == 1)
      assert(encoded.statistics.denseBlocks == 1)
      assert(encoded.statistics.sparseBlocks == 1)

      val observed = ArrayBuffer.empty[Int]
      val random = new Random(0x51534d32L)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      configure(dut.io.cfg.bits, frameId = 121)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var inputIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 50000) {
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

      assert(cycles < 50000, "UInt32 QSM1 compressor timed out")
      assert(observed.toVector == encoded.bytes)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.blockCount.expect(3.U)
      dut.io.result.bits.outputBytes(0).expect(encoded.bytes.size.U)
    }
  }

  it should "decode independent UInt32 QSM1 bytes within the error bound" in {
    test(new QuantizedSparseMapSimpleIntDecompressor(
      sampleBits = 32,
      maxBlockSize = 8,
      inBytes = 4,
      parallelLanes = 4
    )) { dut =>
      val bytes = QuantizedSparseMapGolden.compress(
        samples, 32, blockSize, errorBound)
      val expected = QuantizedSparseMapGolden.reconstructAdaptive(
        samples, 32, blockSize, errorBound)
      val beats = bytes.grouped(4).toVector
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0x44454332L)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(
        dut.io.cfg.bits,
        frameId = 122,
        inputItems = bytes.size,
        sourceItems = samples.size,
        elementBits = 32,
        signed = false)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var beatIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 50000) {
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

      assert(cycles < 50000, "UInt32 QSM1 inverse timed out")
      assert(observed.toVector == expected)
      samples.zip(observed).foreach { case (source, decoded) =>
        assert((source - decoded).abs <= errorBound)
      }
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "compose the UInt32 QSM1 pair under independent stalls" in {
    test(new QuantizedSparseMapUInt32Harness) { dut =>
      val expected = QuantizedSparseMapGolden.reconstructAdaptive(
        samples, 32, blockSize, errorBound)
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0x52543251L)

      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)
      configure(dut.io.compressorCfg.bits, frameId = 123)
      pokeCommand(
        dut.io.decompressorCfg.bits,
        frameId = 123,
        inputItems = 0,
        sourceItems = samples.size,
        elementBits = 32,
        signed = false)
      dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)

      while (!dut.io.compressorCfg.ready.peek().litToBoolean ||
          !dut.io.decompressorCfg.ready.peek().litToBoolean) dut.clock.step()
      dut.io.compressorCfg.valid.poke(true.B)
      dut.io.decompressorCfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)

      var inputIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < samples.size && cycles < 60000) {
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

      assert(cycles < 60000, "UInt32 QSM1 connected pair timed out")
      assert(observed.toVector == expected)
      samples.zip(observed).foreach { case (source, decoded) =>
        assert((source - decoded).abs <= errorBound)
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
