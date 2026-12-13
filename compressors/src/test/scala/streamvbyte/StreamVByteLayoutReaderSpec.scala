/*
 * ReMoZ | streamvbyte | StreamVByteLayoutReaderSpec
 *
 * - Reconstruct all 32-bit groups through independent stalls.
 * - Reconstruct a partial final 16-bit group.
 */

package modularhwcomp.formats.streamvbyte

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.StreamVByteGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies bounded key buffering, exact regrouping, and malformed body handling. */
class StreamVByteLayoutReaderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteLayoutReader"

  private case class Observed(
      key: Int,
      payload: BigInt,
      nBytes: Int,
      nValues: Int,
      start: Boolean,
      end: Boolean
  )

  private def configure(dut: StreamVByteLayoutReader, count: Int): Unit = {
    dut.io.cfg.bits.sourceItemCount.poke(count.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def exercise(
      dut: StreamVByteLayoutReader,
      values: Seq[BigInt],
      valueBits: Int,
      seed: Long
  ): Unit = {
    val bytes = StreamVByteGolden.body(values, valueBits)
    val expected = StreamVByteGolden.groups(values, valueBits)
    val observed = ArrayBuffer.empty[Observed]
    val random = new Random(seed)

    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    configure(dut, values.size)

    var sendIndex = 0
    var holding = false
    var cycles = 0
    while (observed.size < expected.size && cycles < 4000) {
      if (!holding && sendIndex < bytes.size && random.nextBoolean()) holding = true
      if (holding) {
        dut.io.in.bits.data.poke(bytes(sendIndex).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke(false.B)
        dut.io.in.bits.frameEnd.poke((sendIndex == bytes.size - 1).B)
        dut.io.in.valid.poke(true.B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.ready.poke(random.nextBoolean().B)
      dut.io.error.valid.expect(false.B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      val outFire = dut.io.out.valid.peek().litToBoolean &&
        dut.io.out.ready.peek().litToBoolean
      if (outFire) {
        observed += Observed(
          dut.io.out.bits.key.peek().litValue.toInt,
          dut.io.out.bits.payload.peek().litValue,
          dut.io.out.bits.nBytes.peek().litValue.toInt,
          dut.io.out.bits.nValues.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )
      }
      dut.clock.step()
      if (inFire) {
        sendIndex += 1
        holding = false
      }
      cycles += 1
    }

    assert(cycles < 4000)
    assert(sendIndex == bytes.size)
    assert(observed.size == expected.size)
    observed.zip(expected).foreach { case (actual, group) =>
      assert(actual == Observed(group.key, group.payload, group.nBytes,
        group.nValues, group.frameStart, group.frameEnd))
    }
  }

  it should "reconstruct all 32-bit groups through independent stalls" in {
    test(new StreamVByteLayoutReader(valueBits = 32, maxValuesPerFrame = 16)) { dut =>
      exercise(dut, Seq[BigInt](
        0, 255, 256, 65535, 65536, 16777215, 16777216,
        BigInt("ffffffff", 16), 7
      ), valueBits = 32, seed = 0x52454144L)
    }
  }

  it should "reconstruct a partial final 16-bit group" in {
    test(new StreamVByteLayoutReader(valueBits = 16, maxValuesPerFrame = 8)) { dut =>
      exercise(dut, Seq[BigInt](1, 255, 256, 65535, 0x1234),
        valueBits = 16, seed = 0x31364249L)
    }
  }

  it should "reject capacity, malformed partial keys, and missing final markers" in {
    test(new StreamVByteLayoutReader(valueBits = 32, maxValuesPerFrame = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      configure(dut, count = 9)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.clock.step()

      configure(dut, count = 2)
      dut.io.in.bits.data.poke(0x10.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()

      configure(dut, count = 1)
      dut.io.in.bits.data.poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.bits.data.poke(7.U)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
    }
  }

  it should "preserve exact groups with synchronous explicit key storage" in {
    test(new StreamVByteLayoutReader(
      valueBits = 32,
      maxValuesPerFrame = 16,
      useSynchronousKeyStorage = true,
      useExplicitBlockRamKeyStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      exercise(
        dut,
        Seq[BigInt](
          0, 255, 256, 65535,
          65536, 16777215, 16777216, BigInt("ffffffff", 16),
          1, 2, 3, 4, 0x1234, 0x123456, 0x12345678, 7
        ),
        valueBits = 32,
        seed = 0x4252414dL
      )
    }
  }
}
