/*
 * ReMoZ | sz3 | Sz3DualBankReconstructedValueBufferSpec
 *
 * - Reconstruct in one bank while an older ordered frame is stalled.
 * - Abort only the feedback bank and preserve the older drain.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Bank ownership, ordered drain, overlap, and selective-abort coverage. */
class Sz3DualBankReconstructedValueBufferSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3DualBankReconstructedValueBuffer"

  private def configure(
      dut: Sz3DualBankReconstructedValueBuffer,
      frameId: Int,
      count: Int
  ): Unit = {
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sampleCount.poke(count.U)
    dut.io.cfg.bits.preloadSource.poke(false.B)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def issueVisit(
      dut: Sz3DualBankReconstructedValueBuffer,
      frameId: Int,
      ordinal: Int,
      count: Int
  ): Unit = {
    dut.io.visit.bits.frameId.poke(frameId.U)
    dut.io.visit.bits.visitOrdinal.poke(ordinal.U)
    dut.io.visit.bits.currentIndex.poke(ordinal.U)
    dut.io.visit.bits.firstIndex.poke(0.U)
    dut.io.visit.bits.secondIndex.poke(0.U)
    dut.io.visit.bits.kind.poke(
      (if (ordinal == 0) Sz3InterpolationKind.Zero
       else Sz3InterpolationKind.CopyLeft))
    dut.io.visit.bits.level.poke((if (ordinal == 0) 0 else 1).U)
    dut.io.visit.bits.stride.poke((if (ordinal == 0) 0 else 1).U)
    dut.io.visit.bits.frameStart.poke((ordinal == 0).B)
    dut.io.visit.bits.frameEnd.poke((ordinal == count - 1).B)
    dut.io.visit.valid.poke(true.B)

    var cycles = 0
    while (!dut.io.visit.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.clock.step()
    dut.io.visit.valid.poke(false.B)
  }

  private def acceptOperands(
      dut: Sz3DualBankReconstructedValueBuffer
  ): Unit = {
    var cycles = 0
    while (!dut.io.operands.valid.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.io.operands.ready.poke(true.B)
    dut.clock.step()
    dut.io.operands.ready.poke(false.B)
  }

  private def commit(
      dut: Sz3DualBankReconstructedValueBuffer,
      frameId: Int,
      ordinal: Int,
      count: Int,
      value: Int
  ): Unit = {
    dut.io.write.bits.frameId.poke(frameId.U)
    dut.io.write.bits.sampleIndex.poke(ordinal.U)
    dut.io.write.bits.value.poke(value.U)
    dut.io.write.bits.frameStart.poke((ordinal == 0).B)
    dut.io.write.bits.frameEnd.poke((ordinal == count - 1).B)
    dut.io.write.valid.poke(true.B)

    var cycles = 0
    while (!dut.io.write.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.clock.step()
    dut.io.write.valid.poke(false.B)
  }

  private def reconstructFrame(
      dut: Sz3DualBankReconstructedValueBuffer,
      frameId: Int,
      values: Seq[Int]
  ): Unit = {
    values.indices.foreach { ordinal =>
      issueVisit(dut, frameId, ordinal, values.size)
      acceptOperands(dut)
      commit(dut, frameId, ordinal, values.size, values(ordinal))
    }
  }

  private def initialize(
      dut: Sz3DualBankReconstructedValueBuffer
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.load.valid.poke(false.B)
    dut.io.visit.valid.poke(false.B)
    dut.io.operands.ready.poke(false.B)
    dut.io.write.valid.poke(false.B)
    dut.io.orderedOut.ready.poke(false.B)
    dut.abortCurrent.poke(false.B)
  }

  it should "reconstruct in one bank while an older ordered frame is stalled" in {
    test(new Sz3DualBankReconstructedValueBuffer(maxSamples = 8)) { dut =>
      initialize(dut)
      val first = Seq(11, 22, 33, 44)
      val second = Seq(101, 202, 303)

      configure(dut, 301, first.size)
      reconstructFrame(dut, 301, first)

      var cycles = 0
      while (!(dut.io.cfg.ready.peek().litToBoolean &&
          dut.io.orderedOut.valid.peek().litToBoolean) && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.orderedOut.bits.samples(0).expect(first.head.U)
      dut.io.orderedOut.bits.frameStart.expect(true.B)

      configure(dut, 302, second.size)
      reconstructFrame(dut, 302, second)
      dut.io.cfg.ready.expect(false.B)
      dut.io.orderedOut.valid.expect(true.B)
      dut.io.orderedOut.bits.samples(0).expect(first.head.U)

      val frames = Seq(first, second)
      var frame = 0
      var ordinal = 0
      var sawFreeBankWhileSecondDrained = false
      dut.io.orderedOut.ready.poke(true.B)
      cycles = 0
      while (frame < frames.size && cycles < 100) {
        if (dut.io.orderedOut.valid.peek().litToBoolean) {
          dut.io.orderedOut.bits.samples(0).expect(frames(frame)(ordinal).U)
          dut.io.orderedOut.bits.frameStart.expect((ordinal == 0).B)
          dut.io.orderedOut.bits.frameEnd.expect(
            (ordinal == frames(frame).size - 1).B)
          if (frame == 1 && dut.io.cfg.ready.peek().litToBoolean) {
            sawFreeBankWhileSecondDrained = true
          }
          val last = ordinal == frames(frame).size - 1
          dut.clock.step()
          if (last) {
            frame += 1
            ordinal = 0
          } else {
            ordinal += 1
          }
        } else {
          dut.clock.step()
        }
        cycles += 1
      }
      assert(frame == frames.size)
      assert(sawFreeBankWhileSecondDrained)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "abort only the feedback bank and preserve the older drain" in {
    test(new Sz3DualBankReconstructedValueBuffer(maxSamples = 8)) { dut =>
      initialize(dut)
      val first = Seq(7, 14, 21)
      val recovered = Seq(80, 81)

      configure(dut, 310, first.size)
      reconstructFrame(dut, 310, first)
      var cycles = 0
      while (!(dut.io.cfg.ready.peek().litToBoolean &&
          dut.io.orderedOut.valid.peek().litToBoolean) && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)

      configure(dut, 311, 2)
      issueVisit(dut, 311, ordinal = 0, count = 2)
      acceptOperands(dut)
      dut.abortCurrent.poke(true.B)
      dut.clock.step()
      dut.abortCurrent.poke(false.B)

      cycles = 0
      while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      configure(dut, 312, recovered.size)
      reconstructFrame(dut, 312, recovered)

      val expected = first ++ recovered
      dut.io.orderedOut.ready.poke(true.B)
      var received = 0
      cycles = 0
      while (received < expected.size && cycles < 100) {
        if (dut.io.orderedOut.valid.peek().litToBoolean) {
          dut.io.orderedOut.bits.samples(0).expect(expected(received).U)
          dut.clock.step()
          received += 1
        } else {
          dut.clock.step()
        }
        cycles += 1
      }
      assert(received == expected.size)
      dut.io.error.valid.expect(false.B)
    }
  }
}
