/*
 * ReMoZ | szp | SzpRationalQuantizerSpec
 *
 * - Quantize unsigned 16-bit samples with exact rational arithmetic.
 * - Reject a quantized value outside signed-positive int32.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks exact rational flooring, repeated configuration, and int32 overflow. */
class SzpRationalQuantizerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpRationalQuantizer"

  it should "quantize unsigned 16-bit samples with exact rational arithmetic" in {
    test(new SzpRationalQuantizer(16)) { dut =>
      val samples = Seq(0, 1, 2, 3, 100, 65535)
      val expected = samples.map(value => BigInt(value) * 2 / 3)

      dut.io.cfg.bits.frameId.poke(7.U)
      dut.io.cfg.bits.errNumer.poke(3.U)
      dut.io.cfg.bits.errDenom.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      samples.indices.foreach { index =>
        dut.io.in.bits.samples(0).poke(samples(index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == samples.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.codes(0).expect(expected(index).U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject a quantized value outside signed-positive int32" in {
    test(new SzpRationalQuantizer(32)) { dut =>
      dut.io.cfg.bits.frameId.poke(8.U)
      dut.io.cfg.bits.errNumer.poke(1.U)
      dut.io.cfg.bits.errDenom.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.bits.samples(0).poke("hffffffff".U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
