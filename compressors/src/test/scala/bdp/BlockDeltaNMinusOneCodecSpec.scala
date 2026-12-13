/*
 * ReMoZ | bdp | BlockDeltaNMinusOneCodecSpec
 *
 * - Emit exact N-1 bytes and safely reuse the compressor.
 * - Decode independent N-1 bytes exactly under stalls and reuse.
 */

package modularhwcomp.pipelines.blockdeltapack

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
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
  * Exact bytes, inverse, malformed-stream recovery, stalls, and frame reuse for
  * the BDN1 closest baseline. The golden model is independent of the RTL
  * serializer and deliberately omits the implicit anchor lane from each block.
  */
class BlockDeltaNMinusOneCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockDeltaNMinusOne codec"

  private val SampleBits = 16
  private val BlockSize = 4
  private val BusBytes = 4

  private def configureCompressor(
      dut: BlockDeltaNMinusOneCompressor,
      frameId: Int,
      count: Int
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits.frame, frameId, count, count,
      elementBits = SampleBits, signed = false
    )
    dut.io.cfg.bits.blockSize.poke(BlockSize.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def compress(
      dut: BlockDeltaNMinusOneCompressor,
      values: Seq[BigInt],
      frameId: Int,
      random: Random
  ): Vector[Int] = {
    configureCompressor(dut, frameId, values.size)
    val expected = BlockDeltaPackGolden.compressNMinusOne(
      values, SampleBits, BlockSize
    ).toVector
    val observed = ArrayBuffer.empty[Int]
    var sent = 0
    var holding = false
    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < 30000) {
      if (!holding && sent < values.size && random.nextBoolean()) holding = true
      if (holding) {
        pokeSampleBeat(
          dut.io.in.bits, values(sent),
          start = sent == 0, end = sent == values.size - 1
        )
        dut.io.in.valid.poke(true.B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke((cycles % 5 != 2).B)

      val inputFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        val data = dut.io.out.bits.data.peek().litValue
        for (lane <- 0 until count)
          observed += ((data >> (8 * lane)) & 0xff).toInt
      }
      dut.clock.step()
      if (inputFire) {
        sent += 1
        holding = false
      }
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(cycles < 30000 && sent == values.size)
    assert(observed.toVector == expected)
    dut.io.result.bits.status.expect(StreamStatus.Success)
    dut.io.result.bits.inputItems.expect(values.size.U)
    dut.io.result.bits.outputBytes(0).expect(expected.size.U)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    expected
  }

  private def configureDecompressor(
      dut: BlockDeltaNMinusOneDecompressor,
      frameId: Int,
      byteCount: Int,
      sourceCount: Int
  ): Unit = {
    var waitCycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && waitCycles < 1000) {
      dut.clock.step()
      waitCycles += 1
    }
    assert(waitCycles < 1000,
      s"frame $frameId: inverse did not return to configuration-ready")
    pokeCommand(
      dut.io.cfg.bits, frameId, byteCount, sourceCount,
      elementBits = SampleBits, signed = false
    )
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def feedFrame(
      dut: BlockDeltaNMinusOneDecompressor,
      bytes: Seq[Int],
      frameId: Int,
      sourceCount: Int,
      random: Random,
      stallOutput: Boolean,
      requireAllInput: Boolean = true
  ): Vector[BigInt] = {
    configureDecompressor(dut, frameId, bytes.size, sourceCount)
    val beats = bytes.grouped(BusBytes).toVector
    val observed = ArrayBuffer.empty[BigInt]
    var sent = 0
    var holding = false
    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < 5000) {
      if (!holding && sent < beats.size && random.nextBoolean()) holding = true
      if (holding) {
        val beat = beats(sent)
        val packed = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (value, (byte, lane)) => value | (BigInt(byte) << (8 * lane))
        }
        pokeByteBeat(
          dut.io.in.bits, packed, beat.size,
          start = sent == 0, end = sent == beats.size - 1
        )
        dut.io.in.valid.poke(true.B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke((!stallOutput || cycles % 4 != 1).B)

      val inputFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        observed += dut.io.out.bits.samples(0).peek().litValue
      }
      dut.clock.step()
      if (inputFire) {
        sent += 1
        holding = false
      }
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(cycles < 5000,
      s"frame $frameId: inverse did not produce a terminal result")
    if (requireAllInput) assert(sent == beats.size)
    observed.toVector
  }

  private def consumeResult(dut: BlockDeltaNMinusOneDecompressor): Unit = {
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
  }

  it should "emit exact N-1 bytes and safely reuse the compressor" in {
    test(new BlockDeltaNMinusOneCompressor(
      sampleBits = SampleBits, maxBlockSize = 8, outBytes = BusBytes
    )) { dut =>
      dut.clock.setTimeout(0)
      val random = new Random(0xbd11)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      compress(dut, Seq[BigInt](
        100, 104, 97, 97, 65535, 0, 65535, 1, 42
      ), 71, random)
      compress(dut, Seq[BigInt](1234), 72, random)
      compress(dut, Seq.empty, 73, random)
    }
  }

  it should "decode independent N-1 bytes exactly under stalls and reuse" in {
    test(new BlockDeltaNMinusOneDecompressor(
      sampleBits = SampleBits, maxBlockSize = 8, inBytes = BusBytes
    )) { dut =>
      dut.clock.setTimeout(0)
      val random = new Random(0xbd12)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      val cases = Seq(
        Seq[BigInt](100, 104, 97, 97, 65535, 0, 65535, 1, 42),
        Seq[BigInt](1234),
        Seq.empty[BigInt]
      )
      cases.zipWithIndex.foreach { case (values, index) =>
        val bytes = BlockDeltaPackGolden.compressNMinusOne(
          values, SampleBits, BlockSize
        )
        val observed = feedFrame(
          dut, bytes, 80 + index, values.size, random, stallOutput = true
        )
        assert(observed == values)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.outputItems(0).expect(values.size.U)
        consumeResult(dut)
      }
    }
  }

  it should "reject padding and foreign magic then recover" in {
    test(new BlockDeltaNMinusOneDecompressor(
      sampleBits = SampleBits, maxBlockSize = 8, inBytes = BusBytes
    )) { dut =>
      dut.clock.setTimeout(0)
      val random = new Random(0xbd13)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      val values = Seq[BigInt](1, 2)
      val valid = BlockDeltaPackGolden.compressNMinusOne(
        values, SampleBits, BlockSize
      )
      val badPadding = valid.updated(valid.size - 1, valid.last | 0x80)
      val malformedOutput = feedFrame(
        dut, badPadding, 90, values.size, random, stallOutput = false,
        requireAllInput = false
      )
      assert(malformedOutput.isEmpty)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      consumeResult(dut)

      val foreign = valid.updated(2, 'P'.toInt)
      val foreignOutput = feedFrame(
        dut, foreign, 91, values.size, random, stallOutput = false,
        requireAllInput = false
      )
      assert(foreignOutput.isEmpty)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      consumeResult(dut)

      val recovered = feedFrame(
        dut, valid, 92, values.size, random, stallOutput = true
      )
      assert(recovered == values)
      dut.io.result.bits.status.expect(StreamStatus.Success)
    }
  }
}
