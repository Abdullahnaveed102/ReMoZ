/*
 * ReMoZ | storage | FramedAddressedScratchpadSpec
 *
 * - Preload, retain a stalled read, update, and release one frame.
 * - Reject malformed frame markers without publishing live state.
 */

package modularhwcomp.storage

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

class FramedAddressedScratchpadSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "FramedAddressedScratchpad"

  private def idleInputs(dut: FramedAddressedScratchpad): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.load.valid.poke(false.B)
    dut.io.readRequest.valid.poke(false.B)
    dut.io.readResponse.ready.poke(false.B)
    dut.io.write.valid.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  it should "preload, retain a stalled read, update, and release one frame" in {
    test(new FramedAddressedScratchpad(capacity = 4, dataWidth = 16)) { dut =>
      idleInputs(dut)
      dut.io.cfg.bits.poke(9.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      Seq(10, 20, 30, 40).zipWithIndex.foreach { case (value, index) =>
        dut.io.load.bits.samples(0).poke(value.U)
        dut.io.load.bits.nSamples.poke(1.U)
        dut.io.load.bits.frameStart.poke((index == 0).B)
        dut.io.load.bits.frameEnd.poke((index == 3).B)
        dut.io.load.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.load.valid.poke(false.B)
      dut.io.active.expect(true.B)

      dut.io.readRequest.bits.poke(2.U)
      dut.io.readRequest.valid.poke(true.B)
      dut.clock.step()
      dut.io.readRequest.valid.poke(false.B)
      dut.clock.step()
      dut.io.readResponse.valid.expect(true.B)
      dut.io.readResponse.bits.expect(30.U)
      dut.clock.step(3)
      dut.io.readResponse.valid.expect(true.B)
      dut.io.readResponse.bits.expect(30.U)
      dut.io.readResponse.ready.poke(true.B)
      dut.clock.step()
      dut.io.readResponse.ready.poke(false.B)

      dut.io.write.bits.address.poke(2.U)
      dut.io.write.bits.data.poke(77.U)
      dut.io.write.valid.poke(true.B)
      dut.clock.step()
      dut.io.write.valid.poke(false.B)
      dut.io.readRequest.bits.poke(2.U)
      dut.io.readRequest.valid.poke(true.B)
      dut.clock.step()
      dut.io.readRequest.valid.poke(false.B)
      dut.clock.step()
      dut.io.readResponse.valid.expect(true.B)
      dut.io.readResponse.bits.expect(77.U)
      dut.io.readResponse.ready.poke(true.B)
      dut.clock.step()
      dut.io.readResponse.ready.poke(false.B)

      dut.io.release.bits.poke(9.U)
      dut.io.release.valid.poke(true.B)
      dut.clock.step()
      dut.io.active.expect(false.B)
    }
  }

  it should "reject malformed frame markers without publishing live state" in {
    test(new FramedAddressedScratchpad(capacity = 2, dataWidth = 8)) { dut =>
      idleInputs(dut)
      dut.io.cfg.bits.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      (0 until 2).foreach { index =>
        dut.io.load.bits.samples(0).poke((index + 1).U)
        dut.io.load.bits.nSamples.poke(1.U)
        dut.io.load.bits.frameStart.poke(false.B)
        dut.io.load.bits.frameEnd.poke((index == 1).B)
        dut.io.load.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.load.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.active.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "preserve the same protocol with an explicit block-RAM backend" in {
    test(new FramedAddressedScratchpad(
      capacity = 256, dataWidth = 32, useExplicitBlockRam = true))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--build-jobs", "1")))) { dut =>
      idleInputs(dut)
      dut.io.cfg.bits.poke(13.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      (0 until 256).foreach { index =>
        dut.io.load.bits.samples(0).poke((index * 17).U)
        dut.io.load.bits.nSamples.poke(1.U)
        dut.io.load.bits.frameStart.poke((index == 0).B)
        dut.io.load.bits.frameEnd.poke((index == 255).B)
        dut.io.load.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.load.valid.poke(false.B)
      dut.io.active.expect(true.B)

      def read(address: Int, expected: BigInt): Unit = {
        dut.io.readRequest.bits.poke(address.U)
        dut.io.readRequest.valid.poke(true.B)
        while (!dut.io.readRequest.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.readRequest.valid.poke(false.B)
        dut.io.readResponse.ready.poke(true.B)
        while (!dut.io.readResponse.valid.peekBoolean()) dut.clock.step()
        dut.io.readResponse.bits.expect(expected.U)
        dut.clock.step()
        dut.io.readResponse.ready.poke(false.B)
      }

      read(200, BigInt(3400))
      dut.io.write.bits.address.poke(200.U)
      dut.io.write.bits.data.poke(BigInt("deadbeef", 16).U)
      dut.io.write.valid.poke(true.B)
      while (!dut.io.write.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.write.valid.poke(false.B)
      read(200, BigInt("deadbeef", 16))

      dut.io.release.bits.poke(13.U)
      dut.io.release.valid.poke(true.B)
      while (!dut.io.release.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.active.expect(false.B)
    }
  }
}
