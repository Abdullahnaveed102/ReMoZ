/*
 * ReMoZ | infrastructure | FramedSampleGuardSpec
 *
 * - Forward every field under stalls and count accepted scalars.
 * - Complete consecutive single-beat frames independently.
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.stage.ChiselStage
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

class FramedSampleGuardSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FramedSampleGuard"

  private def pokeBeat(
      dut: FramedSampleGuard,
      samples: Seq[Int],
      nSamples: Int,
      frameStart: Boolean,
      frameEnd: Boolean
  ): Unit = {
    require(samples.length == dut.lanes)
    samples.zipWithIndex.foreach { case (sample, index) =>
      dut.io.in.bits.samples(index).poke(sample.U)
    }
    dut.io.in.bits.nSamples.poke(nSamples.U)
    dut.io.in.bits.frameStart.poke(frameStart.B)
    dut.io.in.bits.frameEnd.poke(frameEnd.B)
  }
  private def arm(dut: FramedSampleGuard, expectedSamples: Int): Unit = {
    dut.io.clear.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.cfg.bits.expectedSamples.poke(expectedSamples.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }


  it should "forward every field under stalls and count accepted scalars" in {
    test(new FramedSampleGuard(ScalarFormat.UInt(16), lanes = 4)) {
      dut =>
        arm(dut, expectedSamples = 6)

        pokeBeat(
          dut,
          samples = Seq(0x101, 0x202, 0x303, 0x404),
          nSamples = 4,
          frameStart = true,
          frameEnd = false
        )
        dut.io.in.valid.poke(true.B)

        // A legal beat remains visible and bit-exact while its sink stalls.
        for (_ <- 0 until 3) {
          dut.io.in.ready.expect(false.B)
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.samples(0).expect(0x101.U)
          dut.io.out.bits.samples(1).expect(0x202.U)
          dut.io.out.bits.samples(2).expect(0x303.U)
          dut.io.out.bits.samples(3).expect(0x404.U)
          dut.io.out.bits.nSamples.expect(4.U)
          dut.io.out.bits.frameStart.expect(true.B)
          dut.io.out.bits.frameEnd.expect(false.B)
          dut.io.done.valid.expect(false.B)
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }

        dut.io.out.ready.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.io.done.valid.expect(false.B)
        dut.clock.step()

        pokeBeat(
          dut,
          samples = Seq(0x505, 0x606, 0, 0),
          nSamples = 2,
          frameStart = false,
          frameEnd = true
        )
        dut.io.out.ready.poke(false.B)

        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.samples(0).expect(0x505.U)
        dut.io.out.bits.samples(1).expect(0x606.U)
        dut.io.done.valid.expect(false.B)
        dut.clock.step(2)

        // Completion is aligned with final output acceptance, not input valid.
        dut.io.out.ready.poke(true.B)
        dut.io.done.valid.expect(true.B)
        dut.io.done.bits.acceptedSamples.expect(6.U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        dut.io.in.valid.poke(false.B)
        dut.io.done.valid.expect(false.B)
      }
  }

  it should "complete consecutive single-beat frames independently" in {
    test(new FramedSampleGuard(ScalarFormat.binary32)) { dut =>
      dut.io.out.ready.poke(true.B)
      arm(dut, expectedSamples = 1)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)

      pokeBeat(dut, Seq(0x55), 1, frameStart = true, frameEnd = true)
      dut.io.done.valid.expect(true.B)
      dut.io.done.bits.acceptedSamples.expect(1.U)
      dut.clock.step()

      dut.io.in.valid.poke(false.B)
      dut.io.clear.poke(true.B)
      dut.clock.step()
      dut.io.clear.poke(false.B)
      arm(dut, expectedSamples = 1)
      dut.io.out.ready.poke(true.B)
      pokeBeat(dut, Seq(0x66), 1, frameStart = true, frameEnd = true)
      dut.io.in.valid.poke(true.B)
      dut.io.done.valid.expect(true.B)
      dut.io.done.bits.acceptedSamples.expect(1.U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()

      dut.io.in.valid.poke(false.B)
      dut.io.done.valid.expect(false.B)
    }
  }

  it should "drop malformed beats, report protocol errors, and recover" in {
    test(new FramedSampleGuard(ScalarFormat.SInt(16), lanes = 2)) {
      dut =>
        arm(dut, expectedSamples = 3)
        dut.io.out.ready.poke(false.B)
        dut.io.in.valid.poke(true.B)

        // A malformed beat is diagnosed but never acknowledged or forwarded.
        pokeBeat(dut, Seq(1, 0), 0, frameStart = true, frameEnd = false)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.io.done.valid.expect(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        dut.clock.step()

        dut.io.in.valid.poke(false.B)
        dut.io.clear.poke(true.B)
        dut.clock.step()
        dut.io.clear.poke(false.B)
        arm(dut, expectedSamples = 3)
        dut.io.out.ready.poke(true.B)
        dut.io.in.valid.poke(true.B)

        pokeBeat(dut, Seq(2, 3), 2, frameStart = true, frameEnd = false)
        dut.io.out.valid.expect(true.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        pokeBeat(dut, Seq(4, 0), 1, frameStart = false, frameEnd = true)
        dut.io.done.valid.expect(true.B)
        dut.io.done.bits.acceptedSamples.expect(3.U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        dut.io.in.valid.poke(false.B)
        dut.io.done.valid.expect(false.B)
      }
  }

  it should "reject an invalid lane configuration at elaboration" in {
    assertThrows[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(
        new FramedSampleGuard(ScalarFormat.UInt(8), lanes = 0)
      )
    }
    assertThrows[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(
        new FramedSampleGuard(null, lanes = 1)
      )
    }
  }
}
