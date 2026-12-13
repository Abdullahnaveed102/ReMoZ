/*
 * ReMoZ | szp | SzpRationalIterativeSpec
 *
 * - Quantize repeated values with exact integer arithmetic.
 * - Report signed-positive int32 overflow and recover.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies exact flooring, terminal overflow, and held iterative responses. */
class SzpRationalIterativeSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the iterative SZp rational stages"

  it should "quantize repeated values with exact integer arithmetic" in {
    test(new SzpRationalQuantizerIterative(16, 2)) { dut =>
      val samples = Seq(0, 1, 2, 3, 100, 65535)
      val expected = samples.map(value => BigInt(value) * 2 / 3)

      dut.io.cfg.bits.frameId.poke(31.U)
      dut.io.cfg.bits.errNumer.poke(3.U)
      dut.io.cfg.bits.errDenom.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      samples.indices.foreach { index =>
        while (!dut.io.in.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.io.in.bits.samples(0).poke(samples(index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == samples.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 44) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 44, s"two-bit iterative quantizer timed out at item $index")
        dut.io.out.bits.codes(0).expect(expected(index).U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index == samples.size - 1).B)
        dut.clock.step()
      }

      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "report signed-positive int32 overflow and recover" in {
    test(new SzpRationalQuantizerIterative(32)) { dut =>
      dut.io.cfg.bits.frameId.poke(32.U)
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
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.error.valid.peek().litToBoolean && cycles < 70) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 70, "iterative quantizer overflow timed out")
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reconstruct exactly and hold a stalled response" in {
    test(new SzpRationalDequantizerIterative(16, 2)) { dut =>
      dut.io.cfg.bits.frameId.poke(33.U)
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
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 44) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 44, "two-bit iterative dequantizer timed out")
      dut.io.out.bits.samples(0).expect(30.U)
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(30.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject a reconstructed value outside the selected width" in {
    test(new SzpRationalDequantizerIterative(16)) { dut =>
      dut.io.cfg.bits.frameId.poke(34.U)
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
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.error.valid.peek().litToBoolean && cycles < 70) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 70, "iterative dequantizer overflow timed out")
      dut.io.out.valid.expect(false.B)
    }
  }
}
