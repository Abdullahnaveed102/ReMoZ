/*
 * ReMoZ | coding | FixedWidthBlockUnpackerSpec
 *
 * - Recover exactly the declared number of fixed-width codes.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies offset extraction for byte-aligned, padded, and zero-width payloads. */
class FixedWidthBlockUnpackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FixedWidthBlockUnpacker"

  private def drive(
      dut: FixedWidthBlockUnpacker,
      payload: BigInt,
      count: Int,
      width: Int,
      nBits: Int,
      nBytes: Int
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(8.U)
    dut.io.in.bits.tag.blockIndex.poke(0.U)
    dut.io.in.bits.tag.itemCount.poke(count.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    dut.io.in.bits.base.poke(10.U)
    dut.io.in.bits.bitWidth.poke(width.U)
    dut.io.in.bits.nBits.poke(nBits.U)
    dut.io.in.bits.nBytes.poke(nBytes.U)
    dut.io.in.bits.payload.poke(payload.U)
    dut.io.in.valid.poke(true.B)
  }

  it should "recover exactly the declared number of fixed-width codes" in {
    test(new FixedWidthBlockUnpacker(sampleBits = 8, maxBlockSize = 4)) { dut =>
      dut.io.out.ready.poke(true.B)

      drive(dut, BigInt("e4", 16), count = 4, width = 2, nBits = 8, nBytes = 1)
      Seq(0, 1, 2, 3).zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.offsets(index).expect(value.U)
      }
      dut.clock.step()

      drive(dut, BigInt("f21", 16), count = 3, width = 4, nBits = 12, nBytes = 2)
      Seq(1, 2, 15, 0).zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.offsets(index).expect(value.U)
      }
      dut.clock.step()

      drive(dut, 0, count = 4, width = 0, nBits = 0, nBytes = 0)
      for (index <- 0 until 4) dut.io.out.bits.offsets(index).expect(0.U)
    }
  }
}
