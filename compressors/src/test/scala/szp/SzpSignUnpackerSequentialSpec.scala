/*
 * ReMoZ | szp | SzpSignUnpackerSequentialSpec
 *
 * - Validate and hold a full block under output backpressure.
 * - Reject negative zero and sign padding then recover.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies exact sequential sign validation and recovery semantics. */
class SzpSignUnpackerSequentialSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "SzpSignUnpackerSequential"

  private def signPayload(signs: Seq[Boolean]): BigInt =
    signs.zipWithIndex.foldLeft(BigInt(0)) {
      case (payload, (true, index)) =>
        val bitPosition = (index / 8) * 8 + (7 - index % 8)
        payload | (BigInt(1) << bitPosition)
      case (payload, _) => payload
    }

  it should "validate and hold a full block under output backpressure" in {
    test(new SzpSignUnpackerSequential(64)) { dut =>
      val magnitudes =
        (0 until 64).map(index => BigInt(index + 1) * 17)
      val signs = (0 until 64).map(index => (index % 3) == 1)

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.in.bits.tag.frameId.poke(80.U)
      dut.io.in.bits.tag.blockIndex.poke(2.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.bitWidth.poke(16.U)
      dut.io.in.bits.signBytes.poke(8.U)
      dut.io.in.bits.signPayload.poke(signPayload(signs).U)
      magnitudes.zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.magnitudes(index).poke(value.U)
      }
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.in.ready.expect(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 70) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles == 64)
      dut.io.out.bits.tag.frameId.expect(80.U)
      magnitudes.indices.foreach { index =>
        dut.io.out.bits.signs(index).expect(signs(index).B)
        dut.io.out.bits.magnitudes(index).expect(magnitudes(index).U)
      }

      // The atomic result remains stable for an arbitrary downstream stall.
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.magnitudes(63).expect(magnitudes.last.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "reject negative zero and sign padding then recover" in {
    test(new SzpSignUnpackerSequential(8)) { dut =>
      def drive(
          frameId: Int,
          count: Int,
          width: Int,
          signs: Seq[Boolean],
          magnitudes: Seq[BigInt],
          signBytes: Int
      ): Unit = {
        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.tag.frameId.poke(frameId.U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(count.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.bitWidth.poke(width.U)
        dut.io.in.bits.signBytes.poke(signBytes.U)
        dut.io.in.bits.signPayload.poke(signPayload(signs).U)
        (0 until 8).foreach { index =>
          dut.io.in.bits.magnitudes(index).poke(
            magnitudes.lift(index).getOrElse(BigInt(0)).U)
        }
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      def awaitError(limit: Int): Unit = {
        var cycles = 0
        while (!dut.io.error.valid.peek().litToBoolean && cycles < limit) {
          dut.io.out.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < limit)
        dut.io.error.valid.expect(true.B)
        dut.io.in.ready.expect(true.B)
      }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      drive(
        90,
        count = 3,
        width = 8,
        signs = Seq(false, true, false),
        magnitudes = Seq(BigInt(1), BigInt(0), BigInt(2)),
        signBytes = 1
      )
      awaitError(6)

      // Item three is outside itemCount and its sign bit is padding.
      drive(
        91,
        count = 3,
        width = 8,
        signs = Seq(false, false, false, true),
        magnitudes = Seq(BigInt(1), BigInt(2), BigInt(3)),
        signBytes = 1
      )
      awaitError(8)

      drive(
        92,
        count = 3,
        width = 8,
        signs = Seq(false, true, false),
        magnitudes = Seq(BigInt(1), BigInt(2), BigInt(3)),
        signBytes = 1
      )
      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 12) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles == 8)
      dut.io.out.bits.tag.frameId.expect(92.U)
      dut.io.out.bits.signs(1).expect(true.B)
      dut.io.out.bits.magnitudes(1).expect(2.U)
    }
  }
}
