/*
 * ReMoZ | peh | PredictiveEscapeRawFrameWriterSpec
 *
 * - Retain every original sample in a canonical dense-only frame.
 * - Reject bad markers and accept a fresh frame without reset.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Locks exact original-sample retention, stalls, markers, and recovery. */
class PredictiveEscapeRawFrameWriterSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeRawFrameWriter"

  private def initialize(dut: PredictiveEscapeRawFrameWriter): Unit = {
    dut.io.config.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
  }

  private def sendConfig(
      dut: PredictiveEscapeRawFrameWriter,
      frameId: Int,
      count: Int,
      errorBound: Int,
      restart: Int
  ): Unit = {
    dut.io.config.bits.frameId.poke(frameId.U)
    dut.io.config.bits.sampleCount.poke(count.U)
    dut.io.config.bits.errorBound.poke(errorBound.U)
    dut.io.config.bits.restartInterval.poke(restart.U)
    dut.io.config.valid.poke(true.B)
    while (!dut.io.config.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.config.valid.poke(false.B)
  }

  it should "retain every original sample in a canonical dense-only frame" in {
    val samples = Seq(7, 65535, 19, 2048)
    test(new PredictiveEscapeRawFrameWriter(16, signedData = false, 8)) { dut =>
      initialize(dut)
      sendConfig(dut, frameId = 21, samples.size, errorBound = 3, restart = 2)

      for ((sample, index) <- samples.zipWithIndex) {
        dut.io.in.bits.samples(0).poke(sample.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == samples.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      while (!dut.io.out.valid.peekBoolean()) dut.clock.step()
      dut.io.out.bits.frameId.expect(21.U)
      dut.io.out.bits.denseCount.expect(samples.size.U)
      dut.io.out.bits.sideCount.expect(0.U)
      dut.io.out.bits.metadata.expect(((BigInt(2) << 32) | 3).U)
      for (index <- 0 until 8) {
        dut.io.out.bits.denseData(index).expect(
          (if (index < samples.size) samples(index) else 0).U)
        dut.io.out.bits.denseNeedsSide(index).expect(false.B)
      }
      dut.clock.step(3)
      dut.io.out.bits.denseData(1).expect(65535.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject bad markers and accept a fresh frame without reset" in {
    test(new PredictiveEscapeRawFrameWriter(8, signedData = false, 8)) { dut =>
      initialize(dut)
      sendConfig(dut, 1, count = 2, errorBound = 1, restart = 2)
      dut.io.in.bits.samples(0).poke(9.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step(2)

      sendConfig(dut, 2, count = 1, errorBound = 1, restart = 1)
      dut.io.in.bits.samples(0).poke(42.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.out.valid.peekBoolean()) dut.clock.step()
      dut.io.out.bits.denseData(0).expect(42.U)
      dut.clock.step()
    }
  }
}
