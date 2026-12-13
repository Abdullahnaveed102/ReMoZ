/*
 * ReMoZ | shared / lz | LzGreedyMatchExtenderSpec
 *
 * - Include four equal bytes but exclude the terminating mismatch.
 * - Include the final equal boundary byte and classify a short run as no match.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Checks mismatch exclusion, boundary inclusion, minimum length, and offset errors. */
class LzGreedyMatchExtenderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzGreedyMatchExtender"

  private def send(
      dut: LzGreedyMatchExtender,
      current: Int,
      candidate: Int,
      position: Int,
      offset: Int,
      first: Boolean,
      last: Boolean
  ): Unit = {
    dut.io.in.bits.currentByte.poke(current.U)
    dut.io.in.bits.candidateByte.poke(candidate.U)
    dut.io.in.bits.position.poke(position.U)
    dut.io.in.bits.offset.poke(offset.U)
    dut.io.in.bits.first.poke(first.B)
    dut.io.in.bits.lastComparison.poke(last.B)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "include four equal bytes but exclude the terminating mismatch" in {
    test(new LzGreedyMatchExtender(4)) { dut =>
      dut.io.out.ready.poke(false.B)
      (0 until 4).foreach { index =>
        send(dut, 0x40 + index, 0x40 + index, 100 + index, 8,
          first = index == 0, last = false)
      }
      send(dut, 0x99, 0x55, 104, 8, first = false, last = false)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.position.expect(100.U)
      dut.io.out.bits.offset.expect(8.U)
      dut.io.out.bits.length.expect(4.U)
      dut.io.out.bits.matched.expect(true.B)
      dut.clock.step(2)
      dut.io.out.bits.length.expect(4.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "include the final equal boundary byte and classify a short run as no match" in {
    test(new LzGreedyMatchExtender(4)) { dut =>
      dut.io.out.ready.poke(false.B)
      (0 until 3).foreach { index =>
        send(dut, 0x61, 0x61, 200 + index, 4,
          first = index == 0, last = index == 2)
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.length.expect(3.U)
      dut.io.out.bits.matched.expect(false.B)
    }
  }

  it should "reject a zero backward offset" in {
    test(new LzGreedyMatchExtender(4)) { dut =>
      dut.io.out.ready.poke(true.B)
      send(dut, 1, 1, 0, 0, first = true, last = true)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.InvalidOffset)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject a discontinuity in the externally scheduled comparison positions" in {
    test(new LzGreedyMatchExtender(4)) { dut =>
      dut.io.out.ready.poke(true.B)
      send(dut, 1, 1, 10, 4, first = true, last = false)
      send(dut, 2, 2, 12, 4, first = false, last = false)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
    }
  }
}
