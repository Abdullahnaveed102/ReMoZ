/*
 * ReMoZ | szp | SzpMagnitudeUnpackerShiftReservoirSpec
 *
 * - Recover every uint32 width through the reservoir.
 * - Recover representative full 64-item blocks.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.SzpSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Exercises exact layout recovery and validation in the shift-reservoir path. */
class SzpMagnitudeUnpackerShiftReservoirSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "SzpMagnitudeUnpackerShiftReservoir"

  it should "recover every uint32 width through the reservoir" in {
    test(new SzpMagnitudeUnpackerShiftReservoir(4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      (0 to 32).foreach { width =>
        val mask =
          if (width == 0) BigInt(0) else (BigInt(1) << width) - 1
        val values = Seq(mask, mask / 3, BigInt(0))
        val bytes = SzpSimpleIntGolden.packMagnitudes(values, width)

        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.tag.frameId.poke((400 + width).U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(values.size.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.bitWidth.poke(width.U)
        dut.io.in.bits.signBytes.poke(1.U)
        dut.io.in.bits.signPayload.poke(0.U)
        dut.io.in.bits.magnitudeBytes.poke(bytes.size.U)
        dut.io.in.bits.magnitudePayload.poke(
          SzpSimpleIntGolden.bytesToBigInt(bytes).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 100, s"reservoir unpacker timed out at width $width")
        dut.io.out.bits.tag.frameId.expect((400 + width).U)
        values.zipWithIndex.foreach { case (value, index) =>
          dut.io.out.bits.magnitudes(index).expect(value.U)
        }
        dut.clock.step()
      }
    }
  }

  it should "recover representative full 64-item blocks" in {
    test(new SzpMagnitudeUnpackerShiftReservoir(64)) { dut =>
      val random = new Random(0x52535652L)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      Seq(0, 1, 7, 8, 9, 15, 16, 23, 24, 31, 32)
        .foreach { width =>
          val mask =
            if (width == 0) BigInt(0) else (BigInt(1) << width) - 1
          val values = Seq.fill(64) {
            if (width == 0) BigInt(0)
            else BigInt(width, random) & mask
          }
          val bytes = SzpSimpleIntGolden.packMagnitudes(values, width)

          dut.io.in.ready.expect(true.B)
          dut.io.in.bits.tag.frameId.poke((500 + width).U)
          dut.io.in.bits.tag.blockIndex.poke(3.U)
          dut.io.in.bits.tag.itemCount.poke(64.U)
          dut.io.in.bits.tag.lastBlock.poke(true.B)
          dut.io.in.bits.bitWidth.poke(width.U)
          dut.io.in.bits.signBytes.poke(8.U)
          dut.io.in.bits.signPayload.poke(0.U)
          dut.io.in.bits.magnitudeBytes.poke(bytes.size.U)
          dut.io.in.bits.magnitudePayload.poke(
            SzpSimpleIntGolden.bytesToBigInt(bytes).U)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)

          var cycles = 0
          while (!dut.io.out.valid.peek().litToBoolean && cycles < 900) {
            assert(
              !dut.io.error.valid.peek().litToBoolean,
              s"unexpected error at width $width cycle $cycles")
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 900, s"full reservoir block timed out at width $width")
          values.zipWithIndex.foreach { case (value, index) =>
            dut.io.out.bits.magnitudes(index).expect(value.U)
          }
          dut.clock.step()
        }
    }
  }

  it should "reject nonzero high padding and recover on the next block" in {
    test(new SzpMagnitudeUnpackerShiftReservoir(4)) { dut =>
      val values = Seq(BigInt(4), BigInt(2), BigInt(1))
      val bytes = SzpSimpleIntGolden.packMagnitudes(values, 8)
      val validPayload = SzpSimpleIntGolden.bytesToBigInt(bytes)

      def drive(payload: BigInt, frameId: Int): Unit = {
        dut.io.in.bits.tag.frameId.poke(frameId.U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(values.size.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.bitWidth.poke(8.U)
        dut.io.in.bits.signBytes.poke(1.U)
        dut.io.in.bits.signPayload.poke(0.U)
        dut.io.in.bits.magnitudeBytes.poke(bytes.size.U)
        dut.io.in.bits.magnitudePayload.poke(payload.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      drive(validPayload | (BigInt(1) << (15 * 8)), 600)
      var cycles = 0
      while (!dut.io.error.valid.peek().litToBoolean && cycles < 40) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 40)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)

      drive(validPayload, 601)
      cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 40) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 40)
      values.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.magnitudes(index).expect(value.U)
      }
    }
  }
  it should "reject a captured length mismatch and recover" in {
    test(new SzpMagnitudeUnpackerShiftReservoir(4)) { dut =>
      def drive(
          frameId: Int,
          itemCount: Int,
          width: Int,
          magnitudeBytes: Int
      ): Unit = {
        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.tag.frameId.poke(frameId.U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(itemCount.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.bitWidth.poke(width.U)
        dut.io.in.bits.signBytes.poke(1.U)
        dut.io.in.bits.signPayload.poke(0.U)
        dut.io.in.bits.magnitudeBytes.poke(magnitudeBytes.U)
        dut.io.in.bits.magnitudePayload.poke(0.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      // Three nine-bit values require four bytes, not one.
      drive(700, itemCount = 3, width = 9, magnitudeBytes = 1)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      // A clean zero-width block can be accepted during the error pulse.
      drive(701, itemCount = 1, width = 0, magnitudeBytes = 0)
      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 30) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30)
      dut.io.out.bits.tag.frameId.expect(701.U)
      dut.io.out.bits.magnitudes(0).expect(0.U)
    }
  }

}
