/*
 * ReMoZ | zxi1 | SzxSimpleIntDecompressorSpec
 *
 * - Reconstruct reference bytes through independent input and output stalls.
 * - Return MalformedStream for a corrupted header magic.
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand}
import modularhwcomp.testutil.SzxSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks the complete inverse against independently generated reference bytes. */
class SzxSimpleIntDecompressorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxSimpleIntDecompressor"

  it should "reconstruct reference bytes through independent input and output stalls" in {
    test(new SzxSimpleIntDecompressor(sampleBits = 16, maxBlockSize = 8, inBytes = 4)) { dut =>
      val samples = Seq[BigInt](7, 7, 7, 7, 0, 65535, 32768, 1, 100, 101)
      val bytes = SzxSimpleIntGolden.compress(samples, elementBits = 16, blockSize = 4)
      val beats = bytes.grouped(4).toSeq
      val observed = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
      val random = new Random(0xd3c0de)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 51, bytes.size, samples.size,
        elementBits = 16, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var beatIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < samples.size && cycles < 15000) {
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
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.samples(0).peek().litValue,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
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
      assert(observed.map(_._1).toSeq == samples)
      assert(observed.head._2 && observed.tail.forall(!_._2))
      assert(observed.last._3 && observed.dropRight(1).forall(!_._3))

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(bytes.size.U)
      dut.io.result.bits.outputItems(0).expect(samples.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "return MalformedStream for a corrupted header magic" in {
    test(new SzxSimpleIntDecompressor(sampleBits = 16, maxBlockSize = 8, inBytes = 4)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 52, 0, 0, elementBits = 16, signed = false)
      dut.io.cfg.bits.inputCountKnown.poke(false.B)
      dut.io.cfg.bits.sourceCountKnown.poke(false.B)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      pokeByteBeat(dut.io.in.bits, BigInt("31495842", 16), 4, start = true, end = false)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "decode an empty reference stream without producing samples" in {
    test(new SzxSimpleIntDecompressor(sampleBits = 8, maxBlockSize = 8, inBytes = 4)) { dut =>
      val bytes = SzxSimpleIntGolden.compress(Seq.empty, elementBits = 8, blockSize = 4)
      val beats = bytes.grouped(4).toSeq

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 53, bytes.size, 0, elementBits = 8, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      beats.zipWithIndex.foreach { case (beat, index) =>
        val data = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (packed, (value, lane)) => packed | (BigInt(value) << (8 * lane))
        }
        pokeByteBeat(dut.io.in.bits, data, beat.size,
          start = index == 0, end = index == beats.size - 1)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)

      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(bytes.size.U)
      dut.io.result.bits.outputItems(0).expect(0.U)
      dut.io.result.bits.blockCount.expect(0.U)
    }
  }
  it should "dequantize non-unit reference bytes with the C-format clamp" in {
    test(new SzxSimpleIntDecompressor(sampleBits = 8, maxBlockSize = 8, inBytes = 4)) { dut =>
      val samples = Seq[BigInt](250, 251, 255, 10, 11)
      val step = 10
      val bytes = SzxSimpleIntGolden.compress(
        samples, elementBits = 8, blockSize = 3, quantStep = step
      )
      val expected = SzxSimpleIntGolden.reconstruct(
        samples, elementBits = 8, blockSize = 3, quantStep = step
      )
      val observed = ArrayBuffer.empty[BigInt]

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 54, bytes.size, samples.size,
        elementBits = 8, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val beats = bytes.grouped(4).toSeq
      var beatIndex = 0
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 15000) {
        if (beatIndex < beats.size) {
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

        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.clock.step()
        if (inFire) beatIndex += 1
        cycles += 1
      }

      assert(cycles < 15000)
      assert(observed.toSeq == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.blockCount.expect(2.U)
    }
  }

}
