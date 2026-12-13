/*
 * ReMoZ | zxi1 | SzxSimpleIntCompressorSpec
 *
 * - Match constant, full-range, and partial reference blocks under stalls.
 * - Emit only the reference header for an empty source.
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeSampleBeat, pokeSzxConfig}
import modularhwcomp.testutil.SzxSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks the complete hardware compressor byte-for-byte against the C-format model. */
class SzxSimpleIntCompressorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxSimpleIntCompressor"

  it should "match constant, full-range, and partial reference blocks under stalls" in {
    test(new SzxSimpleIntCompressor(sampleBits = 16, maxBlockSize = 8, outBytes = 4)) { dut =>
      val samples = Seq[BigInt](
        7, 7, 7, 7,
        0, 65535, 32768, 1,
        100, 101
      )
      val expected = SzxSimpleIntGolden.compress(samples, elementBits = 16, blockSize = 4)
      val observed = ArrayBuffer.empty[Int]
      val markers = ArrayBuffer.empty[(Boolean, Boolean)]
      val random = new Random(0x5a1c0)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      pokeSzxConfig(dut.io.cfg.bits, 41, samples.size, 16, blockSize = 4)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < expected.size && cycles < 10000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count) observed += ((data >> (8 * lane)) & 0xff).toInt
          markers += ((
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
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
      assert(markers.head._1 && markers.tail.forall(!_._1))
      assert(markers.last._2 && markers.dropRight(1).forall(!_._2))

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(samples.size.U)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "emit only the reference header for an empty source" in {
    test(new SzxSimpleIntCompressor(sampleBits = 8, maxBlockSize = 8, outBytes = 4)) { dut =>
      val expected = SzxSimpleIntGolden.compress(Seq.empty, elementBits = 8, blockSize = 4)
      val observed = ArrayBuffer.empty[Int]

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeSzxConfig(dut.io.cfg.bits, 42, 0, 8, blockSize = 4)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      while (!dut.io.result.valid.peek().litToBoolean) {
        if (dut.io.out.valid.peek().litToBoolean) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count) observed += ((data >> (8 * lane)) & 0xff).toInt
        }
        dut.clock.step()
      }

      assert(observed.toSeq == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.blockCount.expect(0.U)
    }
  }

  it should "match nonempty UInt8 reference bytes and full-range values" in {
    test(new SzxSimpleIntCompressor(
      sampleBits = 8,
      maxBlockSize = 8,
      outBytes = 4
    )) { dut =>
      val samples = Seq[BigInt](0, 255, 128, 7, 7, 9, 250)
      val expected = SzxSimpleIntGolden.compress(
        samples,
        elementBits = 8,
        blockSize = 3,
        quantStep = 1
      )
      val observed = ArrayBuffer.empty[Int]

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeSzxConfig(
        dut.io.cfg.bits,
        frameId = 44,
        sourceItems = samples.size,
        elementBits = 8,
        blockSize = 3,
        quantStep = 1
      )
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var cycles = 0
      while (observed.size < expected.size && cycles < 10000) {
        if (sendIndex < samples.size) {
          pokeSampleBeat(
            dut.io.in.bits,
            samples(sendIndex),
            start = sendIndex == 0,
            end = sendIndex == samples.size - 1
          )
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        val inputFire =
          dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count)
            observed += ((data >> (8 * lane)) & 0xff).toInt
        }
        dut.clock.step()
        if (inputFire) sendIndex += 1
        cycles += 1
      }

      assert(cycles < 10000)
      assert(sendIndex == samples.size)
      assert(observed.toSeq == expected)
      dut.io.in.valid.poke(false.B)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(samples.size.U)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "match non-unit reference bytes including a rounded-to-zero variable block" in {
    test(new SzxSimpleIntCompressor(sampleBits = 16, maxBlockSize = 8, outBytes = 4)) { dut =>
      val samples = Seq[BigInt](10, 11, 12, 17, 200, 201)
      val step = 8
      val expected = SzxSimpleIntGolden.compress(
        samples, elementBits = 16, blockSize = 4, quantStep = step
      )
      val observed = ArrayBuffer.empty[Int]

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeSzxConfig(dut.io.cfg.bits, 43, samples.size, 16,
        blockSize = 4, quantStep = step)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 10000) {
        if (sendIndex < samples.size) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count) observed += ((data >> (8 * lane)) & 0xff).toInt
        }
        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(cycles < 10000)
      assert(observed.toSeq == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.blockCount.expect(2.U)
    }
  }

  it should "reject a zero quantization step before accepting samples" in {
    test(new SzxSimpleIntCompressor(sampleBits = 16, maxBlockSize = 8, outBytes = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeSzxConfig(dut.io.cfg.bits, 44, 1, 16, blockSize = 4, quantStep = 0)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
    }
  }
}
