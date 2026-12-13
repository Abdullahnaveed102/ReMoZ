/*
 * ReMoZ | coding | FramedMsbEntropyBitToByteSpec
 *
 * - Infer the exact bit count and zero-fill the final byte.
 * - Reject an unterminated maximum frame and accept the next one.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks inferred length, MSB order, independent stalls, and bounded recovery. */
class FramedMsbEntropyBitToByteSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FramedMsbEntropyBitToByte"

  private val bits = Seq(1, 0, 1, 1, 0, 0, 1, 0, 1, 1)

  it should "infer the exact bit count and zero-fill the final byte" in {
    test(new FramedMsbEntropyBitToByte(64)) { dut =>
      val random = new Random(0x46524d)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(17.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var infoSeen = false
      var send = 0
      var cycles = 0
      while ((observed.size < 2 || !infoSeen) && cycles < 500) {
        val outReady = random.nextBoolean()
        val infoReady = random.nextBoolean()
        dut.io.out.ready.poke(outReady.B)
        dut.io.info.ready.poke(infoReady.B)
        dut.io.in.valid.poke((send < bits.size).B)
        if (send < bits.size) {
          dut.io.in.bits.bit.poke((bits(send) != 0).B)
          dut.io.in.bits.frameStart.poke((send == 0).B)
          dut.io.in.bits.frameEnd.poke((send == bits.size - 1).B)
        }

        dut.io.error.valid.expect(false.B)
        val inFire =
          send < bits.size && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && outReady) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect((observed.size == 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        if (dut.io.info.valid.peek().litToBoolean && infoReady) {
          dut.io.info.bits.frameId.expect(17.U)
          dut.io.info.bits.bitCount.expect(bits.size.U)
          dut.io.info.bits.byteCount.expect(2.U)
          infoSeen = true
        }
        dut.clock.step()
        if (inFire) send += 1
        cycles += 1
      }

      assert(cycles < 500)
      assert(send == bits.size)
      assert(observed.toSeq == Seq(0xb2, 0xc0))
      assert(infoSeen)
    }
  }

  it should "reject an unterminated maximum frame and accept the next one" in {
    test(new FramedMsbEntropyBitToByte(4)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)

      def configure(frameId: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      configure(1)
      for (index <- 0 until 4) {
        dut.io.in.bits.bit.poke((index == 0).B)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(
        modularhwcomp.protocol.StreamStatus.CapacityExceeded
      )
      dut.clock.step()

      configure(2)
      dut.io.in.bits.bit.poke(true.B)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var sawByte = false
      var sawInfo = false
      var cycles = 0
      while ((!sawByte || !sawInfo) && cycles < 20) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.data.expect(0x80.U)
          dut.io.out.bits.frameStart.expect(true.B)
          dut.io.out.bits.frameEnd.expect(true.B)
          sawByte = true
        }
        if (dut.io.info.valid.peek().litToBoolean) {
          dut.io.info.bits.frameId.expect(2.U)
          dut.io.info.bits.bitCount.expect(1.U)
          dut.io.info.bits.byteCount.expect(1.U)
          sawInfo = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawByte && sawInfo)
    }
  }

  it should "hold terminal byte and inferred metadata independently without turnover" in {
    test(new FramedMsbEntropyBitToByte(16)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(61.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.bits.bit.poke(true.B)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      for (_ <- 0 until 4) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(0x80.U)
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(true.B)
        dut.io.info.valid.expect(true.B)
        dut.io.info.bits.frameId.expect(61.U)
        dut.io.info.bits.bitCount.expect(1.U)
        dut.io.info.bits.byteCount.expect(1.U)
        dut.io.cfg.ready.expect(false.B)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.info.valid.expect(true.B)
      dut.io.cfg.ready.expect(false.B)

      dut.io.info.ready.poke(true.B)
      dut.io.cfg.ready.expect(false.B)
      dut.clock.step()
      dut.io.info.ready.poke(false.B)
      dut.io.info.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "enforce full-byte bubbles and prioritize capacity during recovery" in {
    test(new FramedMsbEntropyBitToByte(9)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)

      def configure(frameId: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def transferBit(
          index: Int,
          end: Boolean,
          malformedStart: Boolean = false
      ): Unit = {
        dut.io.in.bits.bit.poke((index % 2 == 0).B)
        dut.io.in.bits.frameStart.poke(
          (if (malformedStart) true else index == 0).B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      configure(70)
      for (index <- 0 until 8) {
        transferBit(index, end = false)
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0xaa.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)

      transferBit(index = 8, end = true)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0x80.U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.frameId.expect(70.U)
      dut.io.info.bits.bitCount.expect(9.U)
      dut.io.info.bits.byteCount.expect(2.U)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)

      configure(71)
      for (index <- 0 until 8) {
        transferBit(index, end = false)
      }
      dut.io.out.valid.expect(true.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)

      // Both the repeated start marker and missing terminal marker are wrong.
      // CapacityExceeded has defined priority at the ninth accepted bit.
      transferBit(index = 8, end = false, malformedStart = true)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(
        modularhwcomp.protocol.StreamStatus.CapacityExceeded)
      dut.io.out.valid.expect(false.B)
      dut.io.info.valid.expect(false.B)

      // Recovery configuration is accepted on the error-pulse cycle.
      dut.io.cfg.bits.frameId.poke(72.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)

      transferBit(index = 0, end = true)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0x80.U)
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.frameId.expect(72.U)
      dut.io.info.bits.bitCount.expect(1.U)
    }
  }
}
