/*
 * ReMoZ | sz3 | Sz3DecodedFrameReorderBufferSpec
 *
 * - Drain traversal-order commits in original sample order under stalls.
 * - Reject a duplicate address and accept a clean frame afterward.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Checks non-sequential commits, ordered drain, and terminal fault recovery. */
class Sz3DecodedFrameReorderBufferSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3DecodedFrameReorderBuffer"

  private def configure(
      dut: Sz3DecodedFrameReorderBuffer,
      frameId: Int,
      count: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sampleCount.poke(count.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def commit(
      dut: Sz3DecodedFrameReorderBuffer,
      frameId: Int,
      ordinal: Int,
      count: Int,
      index: Int,
      value: Int
  ): Unit = {
    dut.io.commit.bits.frameId.poke(frameId.U)
    dut.io.commit.bits.sampleIndex.poke(index.U)
    dut.io.commit.bits.value.poke(value.U)
    dut.io.commit.bits.frameStart.poke((ordinal == 0).B)
    dut.io.commit.bits.frameEnd.poke((ordinal == count - 1).B)
    dut.io.commit.valid.poke(true.B)
    dut.io.commit.ready.expect(true.B)
    dut.clock.step()
    dut.io.commit.valid.poke(false.B)
  }

  it should "drain traversal-order commits in original sample order under stalls" in {
    test(new Sz3DecodedFrameReorderBuffer(maxSamples = 8)) { dut =>
      val traversal = Seq(0, 4, 2, 6, 1, 3, 5, 7)
      val random = new Random(0x52330)

      dut.io.cfg.valid.poke(false.B)
      dut.io.commit.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      configure(dut, frameId = 91, count = traversal.size)

      traversal.zipWithIndex.foreach { case (index, ordinal) =>
        commit(dut, 91, ordinal, traversal.size, index, 1000 + index)
      }

      var received = 0
      var cycles = 0
      while (received < traversal.size && cycles < 500) {
        dut.io.out.ready.poke(random.nextBoolean().B)
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.samples(0).expect((1000 + received).U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == traversal.size - 1).B)
        }
        val fire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (fire) received += 1
        cycles += 1
      }

      assert(received == traversal.size)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject a duplicate address and accept a clean frame afterward" in {
    test(new Sz3DecodedFrameReorderBuffer(maxSamples = 4)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.commit.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      configure(dut, frameId = 92, count = 2)
      commit(dut, 92, ordinal = 0, count = 2, index = 0, value = 7)
      commit(dut, 92, ordinal = 1, count = 2, index = 0, value = 8)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      configure(dut, frameId = 93, count = 1)
      commit(dut, 93, ordinal = 0, count = 1, index = 0, value = 9)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(9.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
