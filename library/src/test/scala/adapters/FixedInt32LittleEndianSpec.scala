/*
 * ReMoZ | adapters | FixedInt32LittleEndianSpec
 *
 * - Emit exact little-endian bytes with global section markers.
 * - Parse exact bit patterns and reject malformed framing before reuse.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact-byte, inverse, stall, malformed-marker, and reuse tests. */
class FixedInt32LittleEndianSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the fixed-count Int32 little-endian adapters"

  private def driveByte(
      bits: ByteBeat,
      data: Seq[Int],
      index: Int
  ): Unit = {
    bits.data.poke(data.lift(index).getOrElse(0).U)
    bits.nBytes.poke(1.U)
    bits.frameStart.poke((index == 0).B)
    bits.frameEnd.poke((index == data.size - 1).B)
  }

  it should "emit exact little-endian bytes with global section markers" in {
    test(new FixedInt32LittleEndianSerializer(4)) { dut =>
      val words = Seq(
        BigInt("12345678", 16),
        BigInt("fedcba98", 16)
      )
      val expected =
        Seq(0x78, 0x56, 0x34, 0x12, 0x98, 0xba, 0xdc, 0xfe)
      val random = new Random(0x321E)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(7.U)
      dut.io.cfg.bits.itemCount.poke(words.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var send = 0
      var offering = false
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      var cycles = 0
      while (observed.size < expected.size && cycles < 500) {
        if (!offering && send < words.size && random.nextBoolean()) {
          offering = true
        }
        dut.io.in.valid.poke(offering.B)
        dut.io.in.bits.poke(words.lift(send).getOrElse(BigInt(0)).U)
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        dut.io.error.valid.expect(false.B)

        val inFire = offering && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inFire) {
          send += 1
          offering = false
        }
        cycles += 1
      }

      assert(cycles < 500)
      assert(observed.map(_._1).toSeq == expected)
      assert(observed.zipWithIndex.forall {
        case ((_, start, end), index) =>
          start == (index == 0) && end == (index == expected.size - 1)
      })
      dut.io.busy.expect(false.B)
    }
  }

  it should "parse exact bit patterns and reject malformed framing before reuse" in {
    test(new FixedInt32LittleEndianParser(4)) { dut =>
      val valid = Seq(0x00, 0x00, 0x00, 0x80, 0xff, 0xff, 0xff, 0xff)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def configure(frameId: Int, count: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.itemCount.poke(count.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      configure(10, 1)
      val malformed = Seq(1, 2)
      var send = 0
      while (send < malformed.size) {
        dut.io.in.valid.poke(true.B)
        driveByte(dut.io.in.bits, malformed, send)
        val fire = dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      configure(11, 2)
      val observed = ArrayBuffer.empty[BigInt]
      send = 0
      var cycles = 0
      while (observed.size < 2 && cycles < 200) {
        dut.io.in.valid.poke((send < valid.size).B)
        driveByte(dut.io.in.bits, valid, send)
        val inFire =
          send < valid.size && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.peek().litValue
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (inFire) send += 1
        cycles += 1
      }
      assert(observed.toSeq == Seq(
        BigInt("80000000", 16),
        BigInt("ffffffff", 16)
      ))

      configure(12, 0)
      dut.io.busy.expect(false.B)
      dut.io.in.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
