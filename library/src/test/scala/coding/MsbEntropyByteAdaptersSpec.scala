/*
 * ReMoZ | coding | MsbEntropyByteAdaptersSpec
 *
 * - Pack first bits into bit seven and retain exact length.
 * - Discard final-byte padding on the inverse path.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks MSB order, zero padding, exact bit length, and independent stalls. */
class MsbEntropyByteAdaptersSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the MSB entropy byte adapters"

  private val bits =
    Seq(1, 0, 1, 1, 0, 0, 1, 0, 1, 1)

  it should "pack first bits into bit seven and retain exact length" in {
    test(new MsbEntropyBitToByte(64)) { dut =>
      val random = new Random(0x4d5342)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(12.U)
      dut.io.cfg.bits.bitCount.poke(bits.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val bytes = ArrayBuffer.empty[Int]
      var send = 0
      var infoSeen = false
      var cycles = 0
      while ((!infoSeen || bytes.size < 2) && cycles < 500) {
        val outReady = random.nextBoolean()
        val infoReady = random.nextBoolean()
        dut.io.out.ready.poke(outReady.B)
        dut.io.info.ready.poke(infoReady.B)
        if (send < bits.size) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.bit.poke((bits(send) != 0).B)
          dut.io.in.bits.frameStart.poke((send == 0).B)
          dut.io.in.bits.frameEnd.poke((send == bits.size - 1).B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.error.valid.expect(false.B)
        val inFire =
          send < bits.size && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && outReady) {
          dut.io.out.bits.frameStart.expect(bytes.isEmpty.B)
          dut.io.out.bits.frameEnd.expect((bytes.size == 1).B)
          bytes += dut.io.out.bits.data.peek().litValue.toInt
        }
        if (dut.io.info.valid.peek().litToBoolean && infoReady) {
          dut.io.info.bits.frameId.expect(12.U)
          dut.io.info.bits.bitCount.expect(10.U)
          dut.io.info.bits.byteCount.expect(2.U)
          infoSeen = true
        }
        dut.clock.step()
        if (inFire) send += 1
        cycles += 1
      }
      assert(cycles < 500)
      assert(bytes.toSeq == Seq(0xb2, 0xc0))
      assert(infoSeen)
    }
  }

  it should "discard final-byte padding on the inverse path" in {
    test(new MsbByteToEntropyBit(64)) { dut =>
      val random = new Random(0x42544d)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(12.U)
      dut.io.cfg.bits.bitCount.poke(bits.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val inputBytes = Seq(0xb2, 0xc0)
      val observed = ArrayBuffer.empty[Int]
      var send = 0
      var cycles = 0
      while (observed.size < bits.size && cycles < 500) {
        val outReady = random.nextBoolean()
        dut.io.out.ready.poke(outReady.B)
        if (send < inputBytes.size) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.data.poke(inputBytes(send).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((send == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (send == inputBytes.size - 1).B
          )
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.error.valid.expect(false.B)
        val inFire =
          send < inputBytes.size &&
            dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && outReady) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == bits.size - 1).B
          )
          observed +=
            (if (dut.io.out.bits.bit.peek().litToBoolean) 1 else 0)
        }
        dut.clock.step()
        if (inFire) send += 1
        cycles += 1
      }
      assert(cycles < 500)
      assert(observed.toSeq == bits)
    }
  }

  it should "reject invalid packer control and recover after a marker error" in {
    test(new MsbEntropyBitToByte(8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(false.B)

      def offerConfig(bitCount: Int, expectError: Boolean): Unit = {
        dut.io.cfg.bits.frameId.poke(3.U)
        dut.io.cfg.bits.bitCount.poke(bitCount.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        dut.io.error.valid.expect(expectError.B)
        if (expectError) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        }
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      offerConfig(0, expectError = true)
      offerConfig(1, expectError = false)

      // The first bit must carry frameStart. This terminal error discards the
      // partial byte and requires a fresh configuration.
      dut.io.in.bits.bit.poke(true.B)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.io.info.valid.expect(false.B)
      dut.clock.step()

      offerConfig(1, expectError = false)
      dut.io.in.bits.bit.poke(true.B)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0x80.U)
      dut.io.out.bits.nBytes.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.frameId.expect(3.U)
      dut.io.info.bits.bitCount.expect(1.U)
      dut.io.info.bits.byteCount.expect(1.U)

      // Both independently reserved results remain stable while stalled.
      dut.clock.step(2)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0x80.U)
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.bitCount.expect(1.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.info.valid.expect(true.B)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      dut.io.info.ready.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.info.valid.expect(false.B)
    }
  }

  it should "reject malformed byte framing, recover, and leave padding checking external" in {
    test(new MsbByteToEntropyBit(8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      def configure(bitCount: Int, expectError: Boolean): Unit = {
        dut.io.cfg.bits.frameId.poke(9.U)
        dut.io.cfg.bits.bitCount.poke(bitCount.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        dut.io.error.valid.expect(expectError.B)
        if (expectError) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        }
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      configure(0, expectError = true)
      configure(1, expectError = false)

      dut.io.in.bits.data.poke(0x80.U)
      dut.io.in.bits.nBytes.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      configure(1, expectError = false)

      // Nonzero unused low bits are deliberately not inspected by this RTL.
      // They are outside the reciprocal adapter contract's canonical domain.
      dut.io.in.bits.data.poke(0xff.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.bit.expect(true.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step(2)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.bit.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
