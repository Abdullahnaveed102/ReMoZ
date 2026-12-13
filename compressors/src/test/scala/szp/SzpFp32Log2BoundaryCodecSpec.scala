/*
 * ReMoZ | szp | SzpFp32Log2BoundaryCodecSpec
 *
 * - Emit width 26 where mathematical bit_length is 25.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Whole-forward regression for upstream SZp's rounded `log2f` width edge. */
class SzpFp32Log2BoundaryCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpFp32Compressor log2f compatibility"

  it should "emit width 26 where mathematical bit_length is 25" in {
    test(new SzpFp32Compressor(maxFrameSamples = 64, outBytes = 1))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frame.contractVersion.poke(1.U)
      dut.io.cfg.bits.frame.frameId.poke(31.U)
      dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.inputItemCount.poke(2.U)
      dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.sourceItemCount.poke(2.U)
      dut.io.cfg.bits.frame.elementBits.poke(32.U)
      dut.io.cfg.bits.frame.signedData.poke(false.B)
      dut.io.cfg.bits.frame.flags.poke(0.U)
      dut.io.cfg.bits.errorBoundBits.poke(BigInt("3dad9886", 16).U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val samples = Vector(BigInt(0), BigInt("4a2d9886", 16))
      samples.indices.foreach { index =>
        dut.io.in.bits.samples(0).poke(samples(index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 1).B)
        dut.io.in.valid.poke(true.B)
        var cycles = 0
        while (!dut.io.in.ready.peek().litToBoolean && cycles < 1000) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 1000)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      val expected = Vector(
        0x3d, 0xad, 0x98, 0x86,
        0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0,
        0x1a, 0x00, 0xff, 0xff, 0x7f, 0xc0)
      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      var ended = false
      while (!ended && cycles < 5000) {
        dut.io.out.ready.poke(true.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
          ended = dut.io.out.bits.frameEnd.peek().litToBoolean
        }
        dut.clock.step()
        cycles += 1
      }
      assert(ended)
      assert(observed.toVector == expected)
    }
  }
}
