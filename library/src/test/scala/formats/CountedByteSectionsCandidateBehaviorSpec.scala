/*
 * ReMoZ | formats | CountedByteSectionsCandidateBehaviorSpec
 *
 * - Reject an all-empty command then accept a new concatenation.
 * - Reject a misplaced global end then recover on a new split.
 */

package modularhwcomp.formats

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Extra malformed/recovery checks for the prospective public format pair. */
class CountedByteSectionsCandidateBehaviorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Counted byte-section candidate"

  it should "reject an all-empty command then accept a new concatenation" in {
    test(new CountedByteSectionConcatenator(3, 8, 12)) { dut =>
      dut.io.in.foreach(_.valid.poke(false.B))
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(0xabc.U)
      dut.io.cfg.bits.sectionByteCounts.foreach(_.poke(0.U))
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.busy.expect(false.B)
      dut.clock.step()

      dut.io.cfg.bits.sectionByteCounts(0).poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in(0).bits.data.poke(0x5a.U)
      dut.io.in(0).bits.nBytes.poke(1.U)
      dut.io.in(0).bits.frameStart.poke(true.B)
      dut.io.in(0).bits.frameEnd.poke(true.B)
      dut.io.in(0).valid.poke(true.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0x5a.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.complete.valid.expect(true.B)
      dut.io.complete.bits.expect(0xabc.U)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject a misplaced global end then recover on a new split" in {
    test(new CountedByteSectionSplitter(3, 8, 12)) { dut =>
      dut.io.out.foreach(_.ready.poke(true.B))
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(0xabc.U)
      dut.io.cfg.bits.sectionByteCounts(0).poke(1.U)
      dut.io.cfg.bits.sectionByteCounts(1).poke(0.U)
      dut.io.cfg.bits.sectionByteCounts(2).poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.data.poke(0x11.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out(0).valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.busy.expect(false.B)
      dut.io.in.valid.poke(false.B)

      dut.io.cfg.bits.sectionByteCounts(0).poke(0.U)
      dut.io.cfg.bits.sectionByteCounts(1).poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.data.poke(0x22.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out(1).valid.expect(true.B)
      dut.io.out(1).bits.frameStart.expect(true.B)
      dut.io.out(1).bits.frameEnd.expect(false.B)
      dut.clock.step()
      dut.io.in.bits.data.poke(0x33.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.out(1).valid.expect(true.B)
      dut.io.out(1).bits.frameStart.expect(false.B)
      dut.io.out(1).bits.frameEnd.expect(true.B)
      dut.io.complete.valid.expect(true.B)
      dut.io.complete.bits.expect(0xabc.U)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
}
