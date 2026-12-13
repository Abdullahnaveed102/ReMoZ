/*
 * ReMoZ | sz3 | Sz3VisitFeedbackAdapterSpec
 *
 * - Reserve one visit through independently stalled operands and feedback.
 * - Consume mismatched feedback without emitting a write and recover.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks visit identity retention, backpressure, and marker-fault recovery. */
class Sz3VisitFeedbackAdapterSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3VisitFeedbackAdapter"

  private def pokeInput(
      dut: Sz3VisitFeedbackAdapter,
      frameId: Int,
      ordinal: Int,
      index: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.visit.frameId.poke(frameId.U)
    dut.io.in.bits.visit.visitOrdinal.poke(ordinal.U)
    dut.io.in.bits.visit.currentIndex.poke(index.U)
    dut.io.in.bits.visit.firstIndex.poke(0.U)
    dut.io.in.bits.visit.secondIndex.poke(0.U)
    dut.io.in.bits.visit.kind.poke(Sz3InterpolationKind.Zero)
    dut.io.in.bits.visit.level.poke(0.U)
    dut.io.in.bits.visit.stride.poke(0.U)
    dut.io.in.bits.visit.frameStart.poke(start.B)
    dut.io.in.bits.visit.frameEnd.poke(end.B)
    dut.io.in.bits.originalValue.poke((100 + index).U)
    dut.io.in.bits.firstValue.poke(0.U)
    dut.io.in.bits.secondValue.poke(0.U)
  }

  it should "reserve one visit through independently stalled operands and feedback" in {
    test(new Sz3VisitFeedbackAdapter(maxSamples = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.operands.ready.poke(false.B)
      dut.io.feedback.valid.poke(false.B)
      dut.io.write.ready.poke(false.B)

      pokeInput(dut, frameId = 41, ordinal = 3, index = 6,
        start = false, end = false)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.in.ready.expect(false.B)
      dut.io.operands.valid.expect(true.B)
      dut.io.operands.bits.visit.currentIndex.expect(6.U)
      dut.io.feedback.ready.expect(false.B)
      dut.clock.step(3)

      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      dut.io.operands.valid.expect(false.B)
      dut.io.feedback.ready.expect(true.B)

      dut.io.feedback.bits.value.poke("h80000007".U)
      dut.io.feedback.bits.frameStart.poke(false.B)
      dut.io.feedback.bits.frameEnd.poke(false.B)
      dut.io.feedback.valid.poke(true.B)
      dut.clock.step()
      dut.io.feedback.valid.poke(false.B)

      dut.io.write.valid.expect(true.B)
      dut.io.write.bits.frameId.expect(41.U)
      dut.io.write.bits.sampleIndex.expect(6.U)
      dut.io.write.bits.value.expect("h80000007".U)
      dut.io.write.bits.frameStart.expect(false.B)
      dut.io.write.bits.frameEnd.expect(false.B)
      dut.clock.step(2)

      dut.io.write.ready.poke(true.B)
      dut.clock.step()
      dut.io.write.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "consume mismatched feedback without emitting a write and recover" in {
    test(new Sz3VisitFeedbackAdapter(maxSamples = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.operands.ready.poke(true.B)
      dut.io.feedback.valid.poke(false.B)
      dut.io.write.ready.poke(true.B)

      pokeInput(dut, frameId = 42, ordinal = 0, index = 0,
        start = true, end = false)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step() // Release operands.

      dut.io.feedback.bits.value.poke(12.U)
      dut.io.feedback.bits.frameStart.poke(false.B)
      dut.io.feedback.bits.frameEnd.poke(false.B)
      dut.io.feedback.valid.poke(true.B)
      dut.io.feedback.ready.expect(true.B)
      dut.clock.step()
      dut.io.feedback.valid.poke(false.B)

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.write.valid.expect(false.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)

      pokeInput(dut, frameId = 43, ordinal = 0, index = 0,
        start = true, end = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      dut.io.feedback.bits.value.poke(99.U)
      dut.io.feedback.bits.frameStart.poke(true.B)
      dut.io.feedback.bits.frameEnd.poke(true.B)
      dut.io.feedback.valid.poke(true.B)
      dut.clock.step()
      dut.io.feedback.valid.poke(false.B)
      dut.io.write.valid.expect(true.B)
      dut.io.write.bits.sampleIndex.expect(0.U)
      dut.io.write.bits.value.expect(99.U)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }
}
