/*
 * ReMoZ | adapters | RawBlockBinary32NumericViewSpec
 *
 * - Preserve every field and propagate backpressure.
 * - Reject unsupported capacities.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Exact ready/valid and bit-preservation checks for the numeric-view adapter. */
class RawBlockBinary32NumericViewSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "RawBlockBinary32NumericView"

  it should "preserve every field and propagate backpressure" in {
    test(new RawBlockBinary32NumericView(128)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.in.bits.tag.frameId.poke(17.U)
      dut.io.in.bits.tag.blockIndex.poke(9.U)
      dut.io.in.bits.tag.itemCount.poke(128.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.position.poke(73.U)
      dut.io.in.bits.storedBits.poke("hffc12345".U)
      dut.io.in.valid.poke(true.B)

      dut.io.out.valid.expect(true.B)
      dut.io.in.ready.expect(false.B)
      dut.io.out.bits.tag.frameId.expect(17.U)
      dut.io.out.bits.tag.blockIndex.expect(9.U)
      dut.io.out.bits.tag.itemCount.expect(128.U)
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      dut.io.out.bits.position.expect(73.U)
      dut.io.out.bits.storedBits.expect("hffc12345".U)
      dut.clock.step(3)
      dut.io.out.bits.storedBits.expect("hffc12345".U)

      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
    }
  }

  it should "reject unsupported capacities" in {
    assertThrows[IllegalArgumentException] {
      test(new RawBlockBinary32NumericView(0)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new RawBlockBinary32NumericView(4097)) { _ => () }
    }
  }
}
