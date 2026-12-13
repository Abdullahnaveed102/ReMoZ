/*
 * ReMoZ | quantization | BankedBlockStepDequantizerSpec
 *
 * - Reconstruct grouped lanes and reserve the result under stalls.
 * - Saturate adversarial products and retain configuration across blocks.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Covers grouped reconstruction, saturation, configuration lifetime, and stalls. */
class BankedBlockStepDequantizerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BankedBlockStepDequantizer"

  private def configure(
      dut: BankedBlockStepDequantizer,
      frameId: Int,
      step: BigInt
  ): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.quantStep.poke(step.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendBlock(
      dut: BankedBlockStepDequantizer,
      frameId: Int,
      blockIndex: Int,
      base: BigInt,
      bitWidth: Int,
      codes: Seq[BigInt],
      last: Boolean
  ): Unit = {
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.tag.frameId.poke(frameId.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(codes.size.U)
    dut.io.in.bits.tag.lastBlock.poke(last.B)
    dut.io.in.bits.base.poke(base.U)
    dut.io.in.bits.bitWidth.poke(bitWidth.U)
    for (index <- 0 until dut.maxBlockSize) {
      dut.io.in.bits.offsets(index).poke(
        (if (index < codes.size) codes(index) else BigInt(0)).U
      )
    }
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(dut: BankedBlockStepDequantizer): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
  }

  it should "reconstruct grouped lanes and reserve the result under stalls" in {
    test(new BankedBlockStepDequantizer(
      sampleBits = 16, maxBlockSize = 6, parallelLanes = 2
    )) { dut =>
      configure(dut, frameId = 31, step = 4)
      sendBlock(dut, 31, 0, base = 10, bitWidth = 3,
        codes = Seq[BigInt](0, 1, 2, 5), last = true)
      waitForResult(dut)

      Seq(10, 14, 18, 30, 0, 0).zipWithIndex.foreach {
        case (value, index) => dut.io.out.bits.samples(index).expect(value.U)
      }
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(3).expect(30.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "saturate adversarial products and retain configuration across blocks" in {
    test(new BankedBlockStepDequantizer(
      sampleBits = 8, maxBlockSize = 4, parallelLanes = 2
    )) { dut =>
      configure(dut, frameId = 32, step = 200)
      sendBlock(dut, 32, 0, base = 100, bitWidth = 1,
        codes = Seq[BigInt](0, 1), last = false)
      waitForResult(dut)
      dut.io.out.bits.samples(0).expect(100.U)
      dut.io.out.bits.samples(1).expect(255.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(false.B)

      dut.io.out.ready.poke(false.B)
      sendBlock(dut, 32, 1, base = 1, bitWidth = 1,
        codes = Seq[BigInt](1), last = true)
      waitForResult(dut)
      dut.io.out.bits.samples(0).expect(201.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
