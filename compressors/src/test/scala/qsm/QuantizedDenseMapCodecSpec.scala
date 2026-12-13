/*
 * ReMoZ | qsm | QuantizedDenseMapCodecSpec
 *
 * - Emit exact dense-only bytes and safely reuse the compressor.
 * - Decode bounded representatives under stalls and reuse.
 */

package modularhwcomp.pipelines.quantizedsparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand, pokeSampleBeat}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact bytes, bounded inverse, stalls, reuse, rejection, and recovery for QSD1. */
class QuantizedDenseMapCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "QuantizedDenseMap codec"

  private val SampleBits = 16
  private val BlockSize = 16
  private val BusBytes = 4
  private val ErrorBound = 1

  private def littleEndian(value: BigInt, count: Int): Vector[Int] =
    Vector.tabulate(count)(index => ((value >> (8 * index)) & 0xff).toInt)

  private def pack(values: Seq[BigInt], width: Int): Vector[Int] = {
    if (width == 0) Vector.empty
    else {
      val packed = values.zipWithIndex.foldLeft(BigInt(0)) {
        case (bits, (value, index)) => bits | (value << (index * width))
      }
      littleEndian(packed, (values.size * width + 7) / 8)
    }
  }

  /** Independent ordinary-Scala model of the dense-only byte contract. */
  private def golden(values: Seq[BigInt]): Vector[Int] = {
    val header = Vector('Q', 'S', 'D', '1', 16, BlockSize, 0, 0) ++
      littleEndian(ErrorBound, 4) ++ littleEndian(values.size, 8)
    header ++ values.grouped(BlockSize).flatMap { block =>
      val indices = block.map(value => (value + ErrorBound) / 3)
      val width = indices.map(_.bitLength).max
      Vector(QuantizedSparseMapMode.DenseQuantized,
        block.size, width) ++ pack(indices, width)
    }.toVector
  }

  private def reconstructed(values: Seq[BigInt]): Vector[BigInt] =
    values.map(value => (((value + ErrorBound) / 3) * 3).min(65535)).toVector

  private def configureCompressor(
      dut: QuantizedDenseMapSimpleIntCompressor,
      frameId: Int,
      count: Int
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(dut.io.cfg.bits.frame, frameId, count, count,
      elementBits = SampleBits, signed = false)
    dut.io.cfg.bits.blockSize.poke(BlockSize.U)
    dut.io.cfg.bits.errorBound.poke(ErrorBound.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def compress(
      dut: QuantizedDenseMapSimpleIntCompressor,
      values: Seq[BigInt],
      frameId: Int,
      random: Random
  ): Vector[Int] = {
    configureCompressor(dut, frameId, values.size)
    val expected = golden(values)
    val observed = ArrayBuffer.empty[Int]
    var sent = 0
    var holding = false
    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < 30000) {
      if (!holding && sent < values.size && random.nextBoolean()) holding = true
      if (holding) {
        pokeSampleBeat(dut.io.in.bits, values(sent),
          start = sent == 0, end = sent == values.size - 1)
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
      dut: QuantizedDenseMapSimpleIntDecompressor,
      frameId: Int,
      byteCount: Int,
      sourceCount: Int
  ): Unit = {
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000)
    pokeCommand(dut.io.cfg.bits, frameId, byteCount, sourceCount,
      elementBits = SampleBits, signed = false)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def feedFrame(
      dut: QuantizedDenseMapSimpleIntDecompressor,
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
    while (!dut.io.result.valid.peek().litToBoolean && cycles < 30000) {
      if (!holding && sent < beats.size && random.nextBoolean()) holding = true
      if (holding) {
        val beat = beats(sent)
        val packed = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (value, (byte, lane)) => value | (BigInt(byte) << (8 * lane))
        }
        pokeByteBeat(dut.io.in.bits, packed, beat.size,
          start = sent == 0, end = sent == beats.size - 1)
        dut.io.in.valid.poke(true.B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke((!stallOutput || cycles % 4 != 1).B)

      val inputFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean)
        observed += dut.io.out.bits.samples(0).peek().litValue
      dut.clock.step()
      if (inputFire) {
        sent += 1
        holding = false
      }
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(cycles < 30000)
    if (requireAllInput) assert(sent == beats.size)
    observed.toVector
  }

  private def consumeResult(dut: QuantizedDenseMapSimpleIntDecompressor): Unit = {
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
  }

  it should "emit exact dense-only bytes and safely reuse the compressor" in {
    test(new QuantizedDenseMapSimpleIntCompressor(
      sampleBits = SampleBits, maxBlockSize = BlockSize, outBytes = BusBytes,
      parallelLanes = 4
    )) { dut =>
      dut.clock.setTimeout(0)
      val random = new Random(0x51534411)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      compress(dut, Seq[BigInt](0, 1, 2, 3, 4, 255, 0, 65535,
        9, 9, 0, 42, 43, 44, 45, 46, 7), 101, random)
      compress(dut, Seq[BigInt](1234), 102, random)
      compress(dut, Seq.empty, 103, random)
    }
  }

  it should "decode bounded representatives under stalls and reuse" in {
    test(new QuantizedDenseMapSimpleIntDecompressor(
      sampleBits = SampleBits, maxBlockSize = BlockSize, inBytes = BusBytes,
      parallelLanes = 4
    )) { dut =>
      dut.clock.setTimeout(0)
      val random = new Random(0x51534412)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      val cases = Seq(
        Seq[BigInt](0, 1, 2, 3, 4, 255, 0, 65535, 9, 42, 43, 44, 45, 46, 7),
        Seq[BigInt](1234),
        Seq.empty[BigInt]
      )
      cases.zipWithIndex.foreach { case (values, index) =>
        val observed = feedFrame(
          dut, golden(values), 110 + index, values.size, random,
          stallOutput = true
        )
        assert(observed == reconstructed(values))
        assert(values.zip(observed).forall {
          case (original, decoded) => (original - decoded).abs <= ErrorBound
        })
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.outputItems(0).expect(values.size.U)
        consumeResult(dut)
      }
    }
  }

  it should "reject noncanonical padding and foreign magic then recover" in {
    test(new QuantizedDenseMapSimpleIntDecompressor(
      sampleBits = SampleBits, maxBlockSize = BlockSize, inBytes = BusBytes,
      parallelLanes = 4
    )) { dut =>
      dut.clock.setTimeout(0)
      val random = new Random(0x51534413)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      val values = Seq[BigInt](1, 2)
      val valid = golden(values)
      val badPadding = valid.updated(valid.size - 1, valid.last | 0x80)
      assert(feedFrame(dut, badPadding, 120, values.size, random,
        stallOutput = false, requireAllInput = false).isEmpty)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      consumeResult(dut)

      val foreign = valid.updated(2, 'M'.toInt)
      assert(feedFrame(dut, foreign, 121, values.size, random,
        stallOutput = false, requireAllInput = false).isEmpty)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      consumeResult(dut)

      val recovered = feedFrame(
        dut, valid, 122, values.size, random, stallOutput = true
      )
      assert(recovered == reconstructed(values))
      dut.io.result.bits.status.expect(StreamStatus.Success)
    }
  }
}
