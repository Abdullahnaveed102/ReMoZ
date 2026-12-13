/*
 * ReMoZ | streamvbyte | StreamVByteSimpleIntDecompressorSpec
 *
 * - Reconstruct exact 32-bit reference bytes through independent stalls.
 * - Reconstruct a partial 16-bit frame and an empty frame.
 */

package modularhwcomp.pipelines.streamvbyte

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand}
import modularhwcomp.testutil.StreamVByteGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks complete inverse reconstruction and terminal malformed-stream handling. */
class StreamVByteSimpleIntDecompressorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteSimpleIntDecompressor"

  private def configure(
      dut: StreamVByteSimpleIntDecompressor,
      frameId: Int,
      byteCount: Int,
      sourceCount: Int,
      bits: Int,
      sourceKnown: Boolean = true
  ): Unit = {
    pokeCommand(dut.io.cfg.bits, frameId, byteCount, sourceCount,
      elementBits = bits, signed = false)
    dut.io.cfg.bits.sourceCountKnown.poke(sourceKnown.B)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def packedBeat(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.map { case (byte, lane) =>
      BigInt(byte) << (8 * lane)
    }.foldLeft(BigInt(0))(_ | _)

  private def exercise(
      dut: StreamVByteSimpleIntDecompressor,
      values: Seq[BigInt],
      bits: Int,
      frameId: Int,
      seed: Long
  ): Unit = {
    val bytes = StreamVByteGolden.file(values, bits)
    val beats = bytes.grouped(4).toSeq
    val observed = ArrayBuffer.empty[BigInt]
    val markers = ArrayBuffer.empty[(Boolean, Boolean)]
    val random = new Random(seed)

    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    configure(dut, frameId, bytes.size, values.size, bits)

    var beatIndex = 0
    var holding = false
    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < 20000) {
      if (!holding && beatIndex < beats.size && random.nextBoolean()) holding = true
      if (holding) {
        pokeByteBeat(dut.io.in.bits, packedBeat(beats(beatIndex)),
          beats(beatIndex).size,
          start = beatIndex == 0,
          end = beatIndex == beats.size - 1)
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
        val count = dut.io.out.bits.nSamples.peek().litValue.toInt
        for (lane <- 0 until count) {
          observed += dut.io.out.bits.samples(lane).peek().litValue
        }
        for (lane <- count until 4) dut.io.out.bits.samples(lane).expect(0.U)
        markers += ((dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean))
      }
      dut.clock.step()
      if (inFire) {
        beatIndex += 1
        holding = false
      }
      cycles += 1
    }

    assert(cycles < 20000)
    assert(beatIndex == beats.size)
    assert(observed.toSeq == values)
    if (values.nonEmpty) {
      assert(markers.head._1 && markers.tail.forall(!_._1))
      assert(markers.last._2 && markers.dropRight(1).forall(!_._2))
    } else {
      assert(markers.isEmpty)
    }
    dut.io.result.bits.status.expect(StreamStatus.Success)
    dut.io.result.bits.inputItems.expect(bytes.size.U)
    dut.io.result.bits.outputItems(0).expect(values.size.U)
    dut.io.result.bits.blockCount.expect(((values.size + 3) / 4).U)
  }

  private def feedAll(
      dut: StreamVByteSimpleIntDecompressor,
      bytes: Seq[Int]
  ): Unit = {
    val beats = bytes.grouped(4).toSeq
    var index = 0
    while (index < beats.size && !dut.io.result.valid.peek().litToBoolean) {
      val beat = beats(index)
      pokeByteBeat(dut.io.in.bits, packedBeat(beat), beat.size,
        start = index == 0, end = index == beats.size - 1)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean &&
          !dut.io.result.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      if (!dut.io.result.valid.peek().litToBoolean) {
        dut.clock.step()
        index += 1
      }
    }
    dut.io.in.valid.poke(false.B)
  }

  it should "reconstruct exact 32-bit reference bytes through independent stalls" in {
    test(new StreamVByteSimpleIntDecompressor(
        sampleBits = 32, maxValuesPerFrame = 16, inBytes = 4)) { dut =>
      exercise(dut, Seq[BigInt](
        0, 255, 256, 65535, 65536, 16777215, 16777216,
        BigInt("ffffffff", 16), 7
      ), bits = 32, frameId = 71, seed = 0x4445434fL)
    }
  }

  it should "reconstruct a partial 16-bit frame and an empty frame" in {
    test(new StreamVByteSimpleIntDecompressor(
        sampleBits = 16, maxValuesPerFrame = 8, inBytes = 4)) { dut =>
      exercise(dut, Seq[BigInt](1, 255, 256, 65535, 0x1234),
        bits = 16, frameId = 72, seed = 0x31364445L)
    }
    test(new StreamVByteSimpleIntDecompressor(
        sampleBits = 32, maxValuesPerFrame = 8, inBytes = 4)) { dut =>
      exercise(dut, Seq.empty, bits = 32, frameId = 73, seed = 0x454d5054L)
    }
  }

  it should "return MalformedStream for a corrupted header and truncated data" in {
    test(new StreamVByteSimpleIntDecompressor(
        sampleBits = 32, maxValuesPerFrame = 8, inBytes = 4)) { dut =>
      val corrupted = StreamVByteGolden.file(Seq[BigInt](1), 32).updated(0, 'X'.toInt)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      configure(dut, 74, corrupted.size, 1, 32)
      feedAll(dut, corrupted)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }

    test(new StreamVByteSimpleIntDecompressor(
        sampleBits = 32, maxValuesPerFrame = 8, inBytes = 4)) { dut =>
      val truncated = StreamVByteGolden.file(
        Seq[BigInt](BigInt("12345678", 16)), 32).dropRight(1)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      configure(dut, 75, truncated.size, 1, 32)
      feedAll(dut, truncated)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "report source-count mismatch and bounded capacity" in {
    test(new StreamVByteSimpleIntDecompressor(
        sampleBits = 32, maxValuesPerFrame = 8, inBytes = 4)) { dut =>
      val bytes = StreamVByteGolden.file(Seq[BigInt](1, 2, 3), 32)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      configure(dut, 76, bytes.size, sourceCount = 2, bits = 32)
      feedAll(dut, bytes)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.status.expect(StreamStatus.LengthMismatch)
    }

    test(new StreamVByteSimpleIntDecompressor(
        sampleBits = 32, maxValuesPerFrame = 8, inBytes = 4)) { dut =>
      val values = Seq.fill[BigInt](9)(1)
      val bytes = StreamVByteGolden.file(values, 32)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      configure(dut, 77, bytes.size, values.size, 32)
      feedAll(dut, bytes)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.status.expect(StreamStatus.CapacityExceeded)
    }
  }

  it should "decode a full production-depth frame from explicit key BRAM" in {
    val values = Seq.tabulate(4096) { index =>
      index & 3 match {
        case 0 => BigInt(index & 0xff)
        case 1 => BigInt(0x100 + index)
        case 2 => BigInt(0x10000 + index)
        case _ => BigInt(0x1000000 + index)
      }
    }
    test(new StreamVByteSimpleIntDecompressor(
      sampleBits = 32,
      maxValuesPerFrame = 4096,
      inBytes = 4,
      useSynchronousKeyStorage = true,
      useExplicitBlockRamKeyStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      exercise(
        dut,
        values,
        bits = 32,
        frameId = 4094,
        seed = 0x53564252L
      )
    }
  }
}
