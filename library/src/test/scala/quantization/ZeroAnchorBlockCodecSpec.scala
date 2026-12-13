/*
 * ReMoZ | quantization | ZeroAnchorBlockCodecSpec
 *
 * - Quantize exactly and use a canonical zero-bit all-zero code block.
 * - Recover bounded representatives and saturate the unsigned maximum.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the exact QSM1-compatible zero-anchor arithmetic and frame lifetime. */
class ZeroAnchorBlockCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZeroAnchorBlock codec"

  private def waitValid(valid: Bool, clock: Clock, limit: Int = 300): Unit = {
    var cycles = 0
    while (!valid.peek().litToBoolean && cycles < limit) {
      clock.step()
      cycles += 1
    }
    assert(cycles < limit)
  }

  it should "quantize exactly and use a canonical zero-bit all-zero code block" in {
    test(new ZeroAnchorBlockQuantizer(
      sampleBits = 8, maxBlockSize = 8, parallelLanes = 2
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.bits.frameId.poke(81.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      def send(index: Int, samples: Seq[Int], last: Boolean): Unit = {
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.tag.frameId.poke(81.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(samples.size.U)
        dut.io.in.bits.tag.lastBlock.poke(last.B)
        for (lane <- 0 until 8) {
          dut.io.in.bits.samples(lane).poke(
            (if (lane < samples.size) samples(lane) else 0).U
          )
        }
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      send(0, Seq(0, 1), last = false)
      waitValid(dut.io.out.valid, dut.clock)
      dut.io.out.bits.base.expect(0.U)
      dut.io.out.bits.bitWidth.expect(0.U)
      dut.io.out.bits.offsets(0).expect(0.U)
      dut.io.out.bits.offsets(1).expect(0.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      val samples = Seq(0, 1, 2, 3, 4, 254, 255)
      val expected = samples.map(value => (value + 1) / 3)
      send(1, samples, last = true)
      waitValid(dut.io.out.valid, dut.clock)
      dut.io.out.bits.bitWidth.expect(7.U)
      expected.zipWithIndex.foreach { case (value, lane) =>
        dut.io.out.bits.offsets(lane).expect(value.U)
      }
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "recover bounded representatives and saturate the unsigned maximum" in {
    test(new ZeroAnchorBlockDequantizer(
      sampleBits = 8, maxBlockSize = 8, parallelLanes = 2
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.bits.frameId.poke(82.U)
      dut.io.cfg.bits.errorBound.poke(127.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.in.bits.tag.frameId.poke(82.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(2.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(0.U)
      dut.io.in.bits.bitWidth.poke(2.U)
      Seq(0, 2).zipWithIndex.foreach { case (value, lane) =>
        dut.io.in.bits.offsets(lane).poke(value.U)
      }
      for (lane <- 2 until 8) dut.io.in.bits.offsets(lane).poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      waitValid(dut.io.out.valid, dut.clock)
      dut.io.out.bits.samples(0).expect(0.U)
      dut.io.out.bits.samples(1).expect(255.U)
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "retain E across blocks and release it only after the last result" in {
    test(new ZeroAnchorBlockDequantizer(
      sampleBits = 16, maxBlockSize = 4, parallelLanes = 2
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      def configure(frameId: Int, errorBound: Int): Unit = {
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.errorBound.poke(errorBound.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def sendBlock(
          frameId: Int,
          blockIndex: Int,
          codes: Seq[Int],
          lastBlock: Boolean
      ): Unit = {
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.tag.frameId.poke(frameId.U)
        dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
        dut.io.in.bits.tag.itemCount.poke(codes.size.U)
        dut.io.in.bits.tag.lastBlock.poke(lastBlock.B)
        dut.io.in.bits.base.poke(0.U)
        dut.io.in.bits.bitWidth.poke(16.U)
        for (lane <- 0 until 4) {
          dut.io.in.bits.offsets(lane).poke(
            (if (lane < codes.size) codes(lane) else 0).U
          )
        }
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      def acceptExpected(frameId: Int, samples: Seq[Int]): Unit = {
        waitValid(dut.io.out.valid, dut.clock)
        dut.io.out.bits.tag.frameId.expect(frameId.U)
        dut.io.out.bits.tag.itemCount.expect(samples.size.U)
        samples.zipWithIndex.foreach { case (sample, lane) =>
          dut.io.out.bits.samples(lane).expect(sample.U)
        }
        dut.clock.step(3)
        dut.io.out.valid.expect(true.B)
        samples.zipWithIndex.foreach { case (sample, lane) =>
          dut.io.out.bits.samples(lane).expect(sample.U)
        }
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }

      configure(frameId = 90, errorBound = 2)
      sendBlock(90, blockIndex = 0, Seq(0, 1, 3), lastBlock = false)
      acceptExpected(90, Seq(0, 5, 15))
      dut.io.cfg.ready.expect(false.B)

      sendBlock(90, blockIndex = 1, Seq(2, 65535), lastBlock = true)
      acceptExpected(90, Seq(10, 65535))
      dut.io.cfg.ready.expect(true.B)

      configure(frameId = 91, errorBound = 1)
      sendBlock(91, blockIndex = 0, Seq(1), lastBlock = true)
      acceptExpected(91, Seq(3))
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
