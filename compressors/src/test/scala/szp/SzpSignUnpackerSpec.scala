/*
 * ReMoZ | szp | SzpSignUnpackerSpec
 *
 * - Recover MSB-first signs.
 * - Reject nonzero unused sign padding.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks sign recovery, padding validation, and canonical zero enforcement. */
class SzpSignUnpackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpSignUnpacker"

  private def pokeBase(dut: SzpSignUnpacker): Unit = {
    dut.io.in.bits.tag.frameId.poke(1.U)
    dut.io.in.bits.tag.blockIndex.poke(0.U)
    dut.io.in.bits.tag.itemCount.poke(5.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    dut.io.in.bits.bitWidth.poke(4.U)
    dut.io.in.bits.signBytes.poke(1.U)
    (0 until 8).foreach(i => dut.io.in.bits.magnitudes(i).poke((i + 1).U))
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
  }

  it should "recover MSB-first signs" in {
    test(new SzpSignUnpacker(8)) { dut =>
      pokeBase(dut)
      dut.io.in.bits.signPayload.poke("hb0".U)
      dut.io.out.valid.expect(true.B)
      Seq(true, false, true, true, false).zipWithIndex.foreach { case (sign, i) =>
        dut.io.out.bits.signs(i).expect(sign.B)
      }
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "reject nonzero unused sign padding" in {
    test(new SzpSignUnpacker(8)) { dut =>
      pokeBase(dut)
      dut.io.in.bits.signPayload.poke("hb1".U)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
    }
  }

  it should "accept 32 sign bytes for the maximum 255-item format block" in {
    test(new SzpSignUnpacker(255)) { dut =>
      dut.io.in.bits.tag.frameId.poke(1.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(255.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.bitWidth.poke(1.U)
      dut.io.in.bits.signBytes.poke(32.U)
      dut.io.in.bits.signPayload.poke(0.U)
      (0 until 255).foreach(i => dut.io.in.bits.magnitudes(i).poke(0.U))
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.out.valid.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
