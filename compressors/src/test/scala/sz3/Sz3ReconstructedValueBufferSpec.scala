/*
 * ReMoZ | sz3 | Sz3ReconstructedValueBufferSpec
 *
 * - Reject malformed source framing and an unreadable dependency.
 * - Reject unsupported counts and complete a recovered decoder frame.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Exercises malformed configuration/source/visit handling and state recovery. */
class Sz3ReconstructedValueBufferSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3ReconstructedValueBuffer"

  private def configure(
      dut: Sz3ReconstructedValueBuffer,
      frameId: Int,
      count: Int,
      preload: Boolean
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sampleCount.poke(count.U)
    dut.io.cfg.bits.preloadSource.poke(preload.B)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  it should "reject malformed source framing and an unreadable dependency" in {
    test(new Sz3ReconstructedValueBuffer(maxSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.load.valid.poke(false.B)
      dut.io.visit.valid.poke(false.B)
      dut.io.operands.ready.poke(true.B)
      dut.io.write.valid.poke(false.B)

      configure(dut, frameId = 70, count = 2, preload = true)
      dut.io.load.bits.samples(0).poke(10.U)
      dut.io.load.bits.nSamples.poke(1.U)
      dut.io.load.bits.frameStart.poke(true.B)
      dut.io.load.bits.frameEnd.poke(true.B)
      dut.io.load.valid.poke(true.B)
      dut.clock.step()
      dut.io.load.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.LengthMismatch)
      dut.clock.step()

      configure(dut, frameId = 71, count = 2, preload = false)
      dut.io.visit.bits.frameId.poke(71.U)
      dut.io.visit.bits.visitOrdinal.poke(0.U)
      dut.io.visit.bits.currentIndex.poke(1.U)
      dut.io.visit.bits.firstIndex.poke(0.U)
      dut.io.visit.bits.secondIndex.poke(1.U)
      dut.io.visit.bits.kind.poke(Sz3InterpolationKind.Linear)
      dut.io.visit.bits.level.poke(1.U)
      dut.io.visit.bits.stride.poke(1.U)
      dut.io.visit.bits.frameStart.poke(true.B)
      dut.io.visit.bits.frameEnd.poke(false.B)
      dut.io.visit.valid.poke(true.B)
      dut.clock.step()
      dut.io.visit.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject unsupported counts and complete a recovered decoder frame" in {
    test(new Sz3ReconstructedValueBuffer(maxSamples = 8)) { dut =>
      dut.io.load.valid.poke(false.B)
      dut.io.visit.valid.poke(false.B)
      dut.io.operands.ready.poke(true.B)
      dut.io.write.valid.poke(false.B)

      configure(dut, frameId = 72, count = 0, preload = false)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()

      configure(dut, frameId = 73, count = 1, preload = false)
      dut.io.visit.bits.frameId.poke(73.U)
      dut.io.visit.bits.visitOrdinal.poke(0.U)
      dut.io.visit.bits.currentIndex.poke(0.U)
      dut.io.visit.bits.firstIndex.poke(0.U)
      dut.io.visit.bits.secondIndex.poke(0.U)
      dut.io.visit.bits.kind.poke(Sz3InterpolationKind.Zero)
      dut.io.visit.bits.level.poke(0.U)
      dut.io.visit.bits.stride.poke(0.U)
      dut.io.visit.bits.frameStart.poke(true.B)
      dut.io.visit.bits.frameEnd.poke(true.B)
      dut.io.visit.valid.poke(true.B)
      dut.clock.step()
      dut.io.visit.valid.poke(false.B)

      dut.io.operands.valid.expect(true.B)
      dut.io.operands.bits.originalValue.expect(0.U)
      dut.io.operands.bits.firstValue.expect(0.U)
      dut.io.operands.bits.secondValue.expect(0.U)
      dut.clock.step()

      dut.io.write.bits.frameId.poke(73.U)
      dut.io.write.bits.sampleIndex.poke(0.U)
      dut.io.write.bits.value.poke("h80000000".U)
      dut.io.write.bits.frameStart.poke(true.B)
      dut.io.write.bits.frameEnd.poke(true.B)
      dut.io.write.valid.poke(true.B)
      dut.io.write.ready.expect(true.B)
      dut.clock.step()
      dut.io.write.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
