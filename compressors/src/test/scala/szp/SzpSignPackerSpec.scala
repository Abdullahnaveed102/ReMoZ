/*
 * ReMoZ | szp | SzpSignPackerSpec
 *
 * - Place delta zero in the most-significant bit of the first byte.
 * - Compute 32 sign bytes for the maximum 255-item format block.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Confirms C-compatible sign order and width-zero omission. */
class SzpSignPackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpSignPacker"

  it should "place delta zero in the most-significant bit of the first byte" in {
    test(new SzpSignPacker(8)) { dut =>
      val signs = Seq(true, false, true, true, false)
      dut.io.in.bits.tag.frameId.poke(1.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(signs.size.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.bitWidth.poke(4.U)
      (0 until 8).foreach { i =>
        dut.io.in.bits.signs(i).poke((i < signs.size && signs(i)).B)
        dut.io.in.bits.magnitudes(i).poke((if (i < signs.size) i + 1 else 0).U)
      }
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.out.bits.signBytes.expect(1.U)
      dut.io.out.bits.signPayload.expect("hb0".U)
    }
  }

  it should "compute 32 sign bytes for the maximum 255-item format block" in {
    test(new SzpSignPacker(255)) { dut =>
      dut.io.in.bits.tag.frameId.poke(1.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(255.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.bitWidth.poke(1.U)
      (0 until 255).foreach { i =>
        dut.io.in.bits.signs(i).poke(false.B)
        dut.io.in.bits.magnitudes(i).poke(0.U)
      }
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.out.bits.signBytes.expect(32.U)
      dut.io.out.bits.signPayload.expect(0.U)
    }
  }
}
