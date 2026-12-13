/*
 * ReMoZ | coding | FixedWidthBlockPackerSpec
 *
 * - Pack codes without crossing block or padding boundaries.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks exact LSB-first payloads, byte padding, and constant-block suppression. */
class FixedWidthBlockPackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FixedWidthBlockPacker"

  private def drive(
      dut: FixedWidthBlockPacker,
      offsets: Seq[Int],
      count: Int,
      width: Int,
      blockIndex: Int
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(8.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(count.U)
    dut.io.in.bits.tag.lastBlock.poke(false.B)
    dut.io.in.bits.base.poke(10.U)
    dut.io.in.bits.bitWidth.poke(width.U)
    for (index <- 0 until 4) dut.io.in.bits.offsets(index).poke(offsets(index).U)
    dut.io.in.valid.poke(true.B)
  }

  it should "pack codes without crossing block or padding boundaries" in {
    test(new FixedWidthBlockPacker(sampleBits = 8, maxBlockSize = 4)) { dut =>
      dut.io.out.ready.poke(true.B)

      drive(dut, Seq(0, 1, 2, 3), count = 4, width = 2, blockIndex = 0)
      dut.io.out.bits.payload.expect("he4".U)
      dut.io.out.bits.nBits.expect(8.U)
      dut.io.out.bits.nBytes.expect(1.U)
      dut.clock.step()

      drive(dut, Seq(1, 2, 15, 0), count = 3, width = 4, blockIndex = 1)
      dut.io.out.bits.payload.expect("hf21".U)
      dut.io.out.bits.nBits.expect(12.U)
      dut.io.out.bits.nBytes.expect(2.U)
      dut.clock.step()

      drive(dut, Seq(0, 0, 0, 0), count = 4, width = 0, blockIndex = 2)
      dut.io.out.bits.payload.expect(0.U)
      dut.io.out.bits.nBits.expect(0.U)
      dut.io.out.bits.nBytes.expect(0.U)
    }
  }
}
