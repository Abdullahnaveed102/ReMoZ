/*
 * ReMoZ | quantization | BlockStepDequantizerSpec
 *
 * - Reconstruct rounded indices and clear unused lanes.
 * - Saturate reconstruction to the selected unsigned format.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies reconstruction, saturation, padding, and widened multiplication. */
class BlockStepDequantizerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockStepDequantizer"

  private def configure(dut: BlockStepDequantizer, frameId: Int, step: BigInt): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.quantStep.poke(step.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def drive(
      dut: BlockStepDequantizer,
      frameId: Int,
      base: BigInt,
      codes: Seq[BigInt],
      width: Int,
      last: Boolean
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(frameId.U)
    dut.io.in.bits.tag.blockIndex.poke(0.U)
    dut.io.in.bits.tag.itemCount.poke(codes.size.U)
    dut.io.in.bits.tag.lastBlock.poke(last.B)
    dut.io.in.bits.base.poke(base.U)
    dut.io.in.bits.bitWidth.poke(width.U)
    for (index <- 0 until dut.maxBlockSize) {
      dut.io.in.bits.offsets(index).poke(if (index < codes.size) codes(index).U else 0.U)
    }
    dut.io.in.valid.poke(true.B)
  }

  it should "reconstruct rounded indices and clear unused lanes" in {
    test(new BlockStepDequantizer(sampleBits = 16, maxBlockSize = 6)) { dut =>
      configure(dut, frameId = 21, step = 4)
      drive(dut, 21, base = 10, Seq[BigInt](0, 0, 1, 2), width = 2, last = true)

      Seq(10, 10, 14, 18, 0, 0).zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.samples(index).expect(value.U)
      }
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "saturate reconstruction to the selected unsigned format" in {
    test(new BlockStepDequantizer(sampleBits = 8, maxBlockSize = 2)) { dut =>
      configure(dut, frameId = 22, step = 10)
      drive(dut, 22, base = 250, Seq[BigInt](0, 1), width = 1, last = true)

      dut.io.out.bits.samples(0).expect(250.U)
      dut.io.out.bits.samples(1).expect(255.U)
      dut.clock.step()
    }
  }

  it should "clamp a full-width product without intermediate overflow" in {
    test(new BlockStepDequantizer(sampleBits = 32, maxBlockSize = 1)) { dut =>
      val maximum = (BigInt(1) << 32) - 1
      configure(dut, frameId = 23, step = maximum)
      drive(dut, 23, base = maximum, Seq(maximum), width = 32, last = true)

      dut.io.out.bits.samples(0).expect(maximum.U)
      dut.clock.step()
    }
  }
}
