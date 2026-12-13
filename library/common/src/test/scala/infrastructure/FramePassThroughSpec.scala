/*
 * ReMoZ | infrastructure | FramePassThroughSpec
 *
 * - Preserve a partial byte frame under randomized output stalls.
 * - Complete a known empty frame without accepting data.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies command/result lifecycle, partial beats, stalls, and empty frames. */
class FramePassThroughSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FramePassThrough"

  it should "preserve a partial byte frame under randomized output stalls" in {
    test(new FramePassThrough(busBytes = 4, moduleId = 7)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      pokeCommand(dut.io.cfg.bits, frameId = 19, inputItems = 7, sourceItems = 7)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val beats = Seq(
        (BigInt("44332211", 16), 4, true, false),
        (BigInt("00776655", 16), 3, false, true)
      )
      val random = new Random(0x51a7)

      beats.foreach { case (data, nBytes, start, end) =>
        pokeByteBeat(dut.io.in.bits, data, nBytes, start, end)
        dut.io.in.valid.poke(true.B)

        var transferred = false
        while (!transferred) {
          val ready = random.nextBoolean()
          dut.io.out.ready.poke(ready.B)
          if (ready) {
            dut.io.out.valid.expect(true.B)
            dut.io.out.bits.data.expect(data.U)
            dut.io.out.bits.nBytes.expect(nBytes.U)
            dut.io.out.bits.frameStart.expect(start.B)
            dut.io.out.bits.frameEnd.expect(end.B)
          }
          transferred = ready && dut.io.in.ready.peek().litToBoolean
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
      }

      dut.io.out.ready.poke(true.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.frameId.expect(19.U)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.sourceId.expect(7.U)
      dut.io.result.bits.inputItems.expect(7.U)
      dut.io.result.bits.outputItems(0).expect(7.U)
      dut.io.result.bits.outputBytes(0).expect(7.U)
      dut.io.result.bits.blockCount.expect(1.U)

      // The result must remain stable while its consumer is stalled.
      dut.clock.step(3)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.inputItems.expect(7.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "complete a known empty frame without accepting data" in {
    test(new FramePassThrough(busBytes = 8, moduleId = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      pokeCommand(dut.io.cfg.bits, frameId = 3, inputItems = 0, sourceItems = 0)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(0.U)
      dut.io.result.bits.outputBytes(0).expect(0.U)
    }
  }
}
