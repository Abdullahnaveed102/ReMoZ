/*
 * ReMoZ | quantization | BlockStepQuantizerSpec
 *
 * - Match exact and rounded SZx indices.
 * - Preserve constant versus rounded-to-zero block semantics.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Covers reference rounding, width detection, padding, and full-width arithmetic. */
class BlockStepQuantizerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockStepQuantizer"

  private def configure(dut: BlockStepQuantizer, frameId: Int, step: BigInt): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.quantStep.poke(step.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def driveBlock(
      dut: BlockStepQuantizer,
      frameId: Int,
      samples: Seq[BigInt],
      minimum: BigInt,
      maximum: BigInt,
      last: Boolean
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(frameId.U)
    dut.io.in.bits.tag.blockIndex.poke(0.U)
    dut.io.in.bits.tag.itemCount.poke(samples.size.U)
    dut.io.in.bits.tag.lastBlock.poke(last.B)
    for (index <- 0 until dut.maxBlockSize) {
      dut.io.in.bits.samples(index).poke(
        if (index < samples.size) samples(index).U else ((BigInt(1) << dut.sampleBits) - 1).U
      )
    }
    dut.io.in.bits.min.poke(minimum.U)
    dut.io.in.bits.max.poke(maximum.U)
    dut.io.in.valid.poke(true.B)
  }

  it should "match exact and rounded SZx indices" in {
    test(new BlockStepQuantizer(sampleBits = 16, maxBlockSize = 6)) { dut =>
      configure(dut, frameId = 11, step = 4)
      driveBlock(dut, 11, Seq[BigInt](10, 11, 12, 17), 10, 17, last = true)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.base.expect(10.U)
      dut.io.out.bits.bitWidth.expect(2.U)
      Seq(0, 0, 1, 2, 0, 0).zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.offsets(index).expect(value.U)
      }
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "preserve constant versus rounded-to-zero block semantics" in {
    test(new BlockStepQuantizer(sampleBits = 8, maxBlockSize = 4)) { dut =>
      configure(dut, frameId = 12, step = 8)
      driveBlock(dut, 12, Seq[BigInt](10, 11), 10, 11, last = false)
      dut.io.out.bits.bitWidth.expect(1.U)
      dut.io.out.bits.offsets(0).expect(0.U)
      dut.io.out.bits.offsets(1).expect(0.U)
      dut.clock.step()

      dut.io.in.bits.tag.blockIndex.poke(1.U)
      dut.io.in.bits.tag.itemCount.poke(3.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (index <- 0 until 4) dut.io.in.bits.samples(index).poke((if (index < 3) 77 else 255).U)
      dut.io.in.bits.min.poke(77.U)
      dut.io.in.bits.max.poke(77.U)
      dut.io.out.bits.bitWidth.expect(0.U)
      for (index <- 0 until 4) dut.io.out.bits.offsets(index).expect(0.U)
      dut.clock.step()
    }
  }

  it should "retain the full unsigned range at step one" in {
    test(new BlockStepQuantizer(sampleBits = 32, maxBlockSize = 2)) { dut =>
      val maximum = (BigInt(1) << 32) - 1
      configure(dut, frameId = 13, step = 1)
      driveBlock(dut, 13, Seq(BigInt(0), maximum), 0, maximum, last = true)

      dut.io.out.bits.bitWidth.expect(32.U)
      dut.io.out.bits.offsets(0).expect(0.U)
      dut.io.out.bits.offsets(1).expect(maximum.U)
      dut.clock.step()
    }
  }
}
