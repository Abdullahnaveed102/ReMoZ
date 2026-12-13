/*
 * ReMoZ | streamvbyte | StreamVByteSimpleIntCompressorSpec
 *
 * - Match every 32-bit width class and a partial group under stalls.
 * - Match a partial 16-bit reference frame.
 */

package modularhwcomp.pipelines.streamvbyte

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand
import modularhwcomp.testutil.StreamVByteGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Compares the complete hardware compressor byte-for-byte with an independent model. */
class StreamVByteSimpleIntCompressorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteSimpleIntCompressor"

  private def configure(
      dut: StreamVByteSimpleIntCompressor,
      frameId: Int,
      count: Int,
      bits: Int
  ): Unit = {
    pokeCommand(dut.io.cfg.bits, frameId, count, count,
      elementBits = bits, signed = false)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def pokeGroup(
      dut: StreamVByteSimpleIntCompressor,
      values: Seq[BigInt],
      groupIndex: Int,
      groupCount: Int
  ): Unit = {
    for (index <- 0 until 4) {
      dut.io.in.bits.samples(index).poke(
        if (index < values.size) values(index).U else BigInt("a5a5", 16).U)
    }
    dut.io.in.bits.nSamples.poke(values.size.U)
    dut.io.in.bits.frameStart.poke((groupIndex == 0).B)
    dut.io.in.bits.frameEnd.poke((groupIndex == groupCount - 1).B)
  }

  private def exercise(
      dut: StreamVByteSimpleIntCompressor,
      values: Seq[BigInt],
      bits: Int,
      frameId: Int,
      seed: Long
  ): Seq[Int] = {
    val groups = values.grouped(4).toSeq
    val expected = StreamVByteGolden.file(values, bits)
    val observed = ArrayBuffer.empty[Int]
    val markers = ArrayBuffer.empty[(Boolean, Boolean)]
    val random = new Random(seed)

    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    configure(dut, frameId, values.size, bits)

    var sendIndex = 0
    var holding = false
    var cycles = 0
    while (observed.size < expected.size && cycles < 60000) {
      if (!holding && sendIndex < groups.size && random.nextBoolean()) holding = true
      if (holding) {
        pokeGroup(dut, groups(sendIndex), sendIndex, groups.size)
        dut.io.in.valid.poke(true.B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      val outFire = dut.io.out.valid.peek().litToBoolean &&
        dut.io.out.ready.peek().litToBoolean
      if (outFire) {
        val data = dut.io.out.bits.data.peek().litValue
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        for (lane <- 0 until count) {
          observed += ((data >> (8 * lane)) & 0xff).toInt
        }
        markers += ((dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean))
      }
      dut.clock.step()
      if (inFire) {
        sendIndex += 1
        holding = false
      }
      cycles += 1
    }

    assert(cycles < 60000)
    assert(sendIndex == groups.size)
    assert(observed.toSeq == expected)
    assert(markers.head._1 && markers.tail.forall(!_._1))
    assert(markers.last._2 && markers.dropRight(1).forall(!_._2))

    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
    dut.io.result.bits.status.expect(StreamStatus.Success)
    dut.io.result.bits.inputItems.expect(values.size.U)
    dut.io.result.bits.outputBytes(0).expect(expected.size.U)
    dut.io.result.bits.blockCount.expect(((values.size + 3) / 4).U)
    observed.toSeq
  }

  it should "match every 32-bit width class and a partial group under stalls" in {
    test(new StreamVByteSimpleIntCompressor(
        sampleBits = 32, maxValuesPerFrame = 16, outBytes = 4)) { dut =>
      val values = Seq[BigInt](
        0, 255, 256, 65535, 65536, 16777215, 16777216,
        BigInt("ffffffff", 16), 7
      )
      exercise(dut, values, bits = 32, frameId = 61, seed = 0x434f4d50L)
    }
  }

  it should "match a partial 16-bit reference frame" in {
    test(new StreamVByteSimpleIntCompressor(
        sampleBits = 16, maxValuesPerFrame = 8, outBytes = 3)) { dut =>
      exercise(dut, Seq[BigInt](1, 255, 256, 65535, 0x1234),
        bits = 16, frameId = 62, seed = 0x3136434fL)
    }
  }

  it should "emit only the exact header for an empty frame" in {
    test(new StreamVByteSimpleIntCompressor(
        sampleBits = 32, maxValuesPerFrame = 8, outBytes = 4)) { dut =>
      val observed = exercise(dut, Seq.empty, bits = 32,
        frameId = 63, seed = 0x454d5054L)
      assert(observed == StreamVByteGolden.header(32, 0))
    }
  }

  it should "reject over-capacity and signed configurations before input" in {
    test(new StreamVByteSimpleIntCompressor(
        sampleBits = 32, maxValuesPerFrame = 8, outBytes = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      configure(dut, frameId = 64, count = 9, bits = 32)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.CapacityExceeded)
      dut.io.in.ready.expect(false.B)

      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 65, 1, 1, elementBits = 32, signed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
    }
  }
  it should "match a full production-depth frame from explicit group BRAM" in {
    test(new StreamVByteSimpleIntCompressor(
        sampleBits = 32,
        maxValuesPerFrame = 4096,
        outBytes = 4,
        useSynchronousGroupStorage = true,
        useExplicitBlockRamGroupStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val values = Seq.tabulate(4096) { index =>
        (index & 3) match {
          case 0 => BigInt(index & 0xff)
          case 1 => BigInt(0x100 + index)
          case 2 => BigInt(0x10000 + index)
          case _ => BigInt(0x1000000 + index)
        }
      }
      exercise(dut, values, bits = 32, frameId = 66, seed = 0x50524f44L)
    }
  }
}
