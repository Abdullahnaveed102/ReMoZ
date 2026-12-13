/*
 * ReMoZ | szp | SzpRationalDequantizerSpec
 *
 * - Reconstruct floor(q*numer/denom) under output stalls.
 * - Reject reconstructed values outside the selected sample width.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks exact inverse-side scaling and malformed-code range protection. */
class SzpRationalDequantizerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpRationalDequantizer"

  it should "reconstruct floor(q*numer/denom) under output stalls" in {
    test(new SzpRationalDequantizer(16)) { dut =>
      dut.io.cfg.bits.frameId.poke(9.U)
      dut.io.cfg.bits.errNumer.poke(3.U)
      dut.io.cfg.bits.errDenom.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.bits.codes(0).poke(20.U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(30.U)
      dut.clock.step(3)
      dut.io.out.bits.samples(0).expect(30.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject reconstructed values outside the selected sample width" in {
    test(new SzpRationalDequantizer(16)) { dut =>
      dut.io.cfg.bits.frameId.poke(10.U)
      dut.io.cfg.bits.errNumer.poke(2.U)
      dut.io.cfg.bits.errDenom.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.codes(0).poke(65536.U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
