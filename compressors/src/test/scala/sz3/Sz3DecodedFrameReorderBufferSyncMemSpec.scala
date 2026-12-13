/*
 * ReMoZ | sz3 | Sz3DecodedFrameReorderBufferSyncMemSpec
 *
 * - Drain traversal-order commits in original order under stalls.
 * - Reject a duplicate and recover for the following frame.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * Applies the baseline reorder-store behaviors to the synchronous-memory
  * implementation, including backpressure and error recovery.
  */
class Sz3DecodedFrameReorderBufferSyncMemSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3DecodedFrameReorderBufferSyncMem"

  private def configure(
      dut: Sz3DecodedFrameReorderBufferSyncMem,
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
      dut: Sz3DecodedFrameReorderBufferSyncMem,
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

  it should "drain traversal-order commits in original order under stalls" in {
    test(new Sz3DecodedFrameReorderBufferSyncMem(maxSamples = 8)) { dut =>
      val traversal = Seq(0, 4, 2, 6, 1, 3, 5, 7)
      val random = new Random(0x52331)

      dut.io.cfg.valid.poke(false.B)
      dut.io.commit.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      configure(dut, frameId = 94, count = traversal.size)

      traversal.zipWithIndex.foreach { case (index, ordinal) =>
        commit(dut, 94, ordinal, traversal.size, index, 2000 + index)
      }

      var received = 0
      var cycles = 0
      while (received < traversal.size && cycles < 500) {
        dut.io.out.ready.poke(random.nextBoolean().B)
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.samples(0).expect((2000 + received).U)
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

  it should "reject a duplicate and recover for the following frame" in {
    test(new Sz3DecodedFrameReorderBufferSyncMem(maxSamples = 4)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.commit.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      configure(dut, frameId = 95, count = 2)
      commit(dut, 95, ordinal = 0, count = 2, index = 0, value = 7)
      commit(dut, 95, ordinal = 1, count = 2, index = 0, value = 8)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      configure(dut, frameId = 96, count = 1)
      commit(dut, 96, ordinal = 0, count = 1, index = 0, value = 9)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 10) {
        dut.clock.step()
        cycles += 1
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(9.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "expose its single-port drain initiation interval explicitly" in {
    test(new Sz3DecodedFrameReorderBufferSyncMem(maxSamples = 4)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.commit.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      configure(dut, frameId = 97, count = 4)
      Seq(2, 0, 3, 1).zipWithIndex.foreach { case (index, ordinal) =>
        commit(dut, 97, ordinal, count = 4, index, value = 3000 + index)
      }

      var cycle = 0
      var fireCycles = Vector.empty[Int]
      while (fireCycles.size < 4 && cycle < 20) {
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.samples(0).expect((3000 + fireCycles.size).U)
          fireCycles :+= cycle
        }
        dut.clock.step()
        cycle += 1
      }

      assert(fireCycles.size == 4)
      assert(
        fireCycles.sliding(2).forall {
          case Seq(first, second) => second - first == 2
          case _                  => true
        },
        s"expected a two-cycle drain initiation interval, got $fireCycles"
      )
    }
  }
}
