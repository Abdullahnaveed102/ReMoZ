/*
 * ReMoZ | shared / zstd | ZstdRawFrameCodecSpec
 *
 * - Emit exact RFC 8878 raw-frame bytes accepted by libzstd.
 * - Validate the complete header before releasing a stalled payload.
 */

package modularhwcomp.formats.zstd

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.Sz3NativeReference
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Byte-exact, reciprocal, malformed-stream, and libzstd interoperability tests. */
class ZstdRawFrameCodecSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the bounded native Zstandard raw-frame codec"

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(i => ((value >> (8 * i)) & 0xff).toInt)

  private def expectedFrame(payload: Seq[Int]): Seq[Int] = {
    val blockHeader = (payload.size << 3) | 1
    Seq(0x28, 0xb5, 0x2f, 0xfd, 0xe0) ++
      le(payload.size, 8) ++ le(blockHeader, 3) ++ payload
  }

  private def driveByte(
      beat: modularhwcomp.protocol.ByteBeat,
      bytes: Seq[Int],
      index: Int
  ): Unit = {
    beat.data.poke(bytes.lift(index).getOrElse(0).U)
    beat.nBytes.poke(1.U)
    beat.frameStart.poke((index == 0).B)
    beat.frameEnd.poke((index == bytes.size - 1).B)
  }

  it should "emit exact RFC 8878 raw-frame bytes accepted by libzstd" in {
    val payload = Seq(0x00, 0x11, 0x22, 0x33, 0x80, 0xff, 0x5a)
    val expected = expectedFrame(payload)
    val observed = ArrayBuffer.empty[Int]

    test(new ZstdRawFrameEncoder(64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(9.U)
      dut.io.cfg.bits.byteCount.poke(payload.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var descriptorSeen = false
      var sent = 0
      var cycles = 0
      val random = new Random(0x8878L)
      while (observed.size < expected.size && cycles < 1000) {
        dut.io.descriptor.ready.poke((cycles >= 2).B)
        val offer = sent < payload.size && random.nextBoolean()
        dut.io.in.valid.poke(offer.B)
        driveByte(dut.io.in.bits, payload, sent)
        dut.io.out.ready.poke(random.nextBoolean().B)

        val descriptorFire = dut.io.descriptor.valid.peek().litToBoolean &&
          dut.io.descriptor.ready.peek().litToBoolean
        if (descriptorFire) {
          dut.io.descriptor.bits.frameId.expect(9.U)
          dut.io.descriptor.bits.uncompressedByteCount.expect(payload.size.U)
          dut.io.descriptor.bits.frameByteCount.expect(expected.size.U)
          descriptorSeen = true
        }
        val inputFire = offer && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == expected.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (inputFire) sent += 1
        cycles += 1
      }
      assert(cycles < 1000 && descriptorSeen && sent == payload.size)
    }

    assert(observed.toSeq == expected)
    val wrapped = le(payload.size, 8) ++ observed
    assert(Sz3NativeReference.zstdDecompress(wrapped) == payload)
  }

  it should "validate the complete header before releasing a stalled payload" in {
    val payload = (0 until 41).map(i => (i * 37 + 5) & 0xff)
    val frame = expectedFrame(payload)

    test(new ZstdRawFrameDecoder(64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(11.U)
      dut.io.cfg.bits.expectedByteCount.poke(payload.size.U)
      dut.io.cfg.bits.frameByteCount.poke(frame.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val random = new Random(0x5a3L)
      val observed = ArrayBuffer.empty[Int]
      var sent = 0
      var descriptorSeen = false
      var cycles = 0
      while (observed.size < payload.size && cycles < 1500) {
        val offer = sent < frame.size && random.nextBoolean()
        dut.io.in.valid.poke(offer.B)
        driveByte(dut.io.in.bits, frame, sent)
        dut.io.descriptor.ready.poke((cycles % 3 != 0).B)
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inputFire = offer && dut.io.in.ready.peek().litToBoolean
        if (dut.io.descriptor.valid.peek().litToBoolean &&
            dut.io.descriptor.ready.peek().litToBoolean) {
          dut.io.descriptor.bits.frameId.expect(11.U)
          dut.io.descriptor.bits.uncompressedByteCount.expect(payload.size.U)
          dut.io.descriptor.bits.frameByteCount.expect(frame.size.U)
          descriptorSeen = true
        }
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == payload.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (inputFire) sent += 1
        cycles += 1
      }
      assert(cycles < 1500 && descriptorSeen && sent == frame.size)
      assert(observed.toSeq == payload)
    }
  }

  it should "reject a non-raw or corrupted frame without releasing payload" in {
    val payload = Seq(1, 2, 3, 4, 5)
    val bad = expectedFrame(payload).updated(4, 0xa0)
    test(new ZstdRawFrameDecoder(32)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(3.U)
      dut.io.cfg.bits.expectedByteCount.poke(payload.size.U)
      dut.io.cfg.bits.frameByteCount.poke(bad.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sent = 0
      var sawError = false
      var sawOutput = false
      var cycles = 0
      while (sent < bad.size && cycles < 200) {
        dut.io.in.valid.poke(true.B)
        driveByte(dut.io.in.bits, bad, sent)
        val fire = dut.io.in.ready.peek().litToBoolean
        sawOutput ||= dut.io.out.valid.peek().litToBoolean
        sawError ||= dut.io.error.valid.peek().litToBoolean
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
        }
        dut.clock.step()
        if (fire) sent += 1
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      sawError ||= dut.io.error.valid.peek().litToBoolean
      assert(cycles < 200 && sawError && !sawOutput)
    }
  }
}
