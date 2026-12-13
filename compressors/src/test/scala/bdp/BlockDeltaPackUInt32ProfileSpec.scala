/*
 * ReMoZ | bdp | BlockDeltaPackUInt32ProfileSpec
 *
 * - Match independent unsigned BDP1 bytes under stalls.
 * - Decode independent unsigned BDP1 bytes exactly under stalls.
 */

package modularhwcomp.pipelines.blockdeltapack

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{BlockDeltaPackCodecConfig, StreamStatus}
import modularhwcomp.testutil.BlockDeltaPackGolden
import modularhwcomp.testutil.ProtocolTestUtils.{
  pokeByteBeat,
  pokeCommand,
  pokeSampleBeat
}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Independent format evidence for the parameterized unsigned 32-bit BDP1 pair.
  *
  * UInt32 is not inferred from the existing signed 32-bit test: unsigned order
  * changes both the anchor and the modular delta interpretation. These checks
  * therefore compare each direction independently against the BDP1 byte model.
  */
class BlockDeltaPackUInt32ProfileSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the UInt32 Block Delta Pack profile"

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
    BigInt("abcdef01", 16),
    BigInt("00010000", 16)
  )
  private val blockSize = 4

  private def configure(
      cfg: BlockDeltaPackCodecConfig,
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
  }

  it should "match independent unsigned BDP1 bytes under stalls" in {
    test(new BlockDeltaPackCompressor(
      sampleBits = 32,
      maxBlockSize = 8,
      outBytes = 4,
      signedData = false
    )) { dut =>
      val expected = BlockDeltaPackGolden.compress(
        samples,
        elementBits = 32,
        blockSize = blockSize,
        signed = false)
      val observed = ArrayBuffer.empty[Int]
      val random = new Random(0x42445031L)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      configure(dut.io.cfg.bits, frameId = 101)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var inputIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 40000) {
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

      assert(cycles < 40000, "UInt32 BDP compressor timed out")
      assert(inputIndex == samples.size)
      assert(observed.toVector == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "decode independent unsigned BDP1 bytes exactly under stalls" in {
    test(new BlockDeltaPackDecompressor(
      sampleBits = 32,
      maxBlockSize = 8,
      inBytes = 4,
      signedData = false
    )) { dut =>
      val bytes = BlockDeltaPackGolden.compress(
        samples,
        elementBits = 32,
        blockSize = blockSize,
        signed = false)
      val beats = bytes.grouped(4).toVector
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0x55333242L)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(
        dut.io.cfg.bits,
        frameId = 102,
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
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 40000) {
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

      assert(cycles < 40000, "UInt32 BDP inverse timed out")
      assert(beatIndex == beats.size)
      assert(observed.toVector == samples)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(bytes.size.U)
      dut.io.result.bits.outputItems(0).expect(samples.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }
}
