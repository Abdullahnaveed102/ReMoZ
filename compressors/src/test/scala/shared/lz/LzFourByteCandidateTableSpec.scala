/*
 * ReMoZ | shared / lz | LzFourByteCandidateTableSpec
 *
 * - Find exact repeated windows and reject candidates beyond the configured offset.
 * - Reject a zero maximum offset before accepting windows.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

private final case class Candidate(position: BigInt, reference: BigInt, offset: BigInt, matched: Boolean)

/** Verifies exact collision checks, offset limits, frame clearing, and stalls. */
class LzFourByteCandidateTableSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzFourByteCandidateTable"


  private def configure(dut: LzFourByteCandidateTable, frameId: Int, maxOffset: Int): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.maxOffset.poke(maxOffset.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def runWindows(
      dut: LzFourByteCandidateTable,
      windows: Seq[(BigInt, Int)]
  ): Seq[Candidate] = {
    val observed = ArrayBuffer.empty[Candidate]
    var sent = 0
    var cycles = 0
    while (observed.size < windows.size) {
      if (sent < windows.size) {
        dut.io.in.bits.word.poke(windows(sent)._1.U)
        dut.io.in.bits.position.poke(windows(sent)._2.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == windows.size - 1).B)
        dut.io.in.valid.poke(true.B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke((cycles % 2 == 0).B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        observed += Candidate(
          dut.io.out.bits.position.peek().litValue,
          dut.io.out.bits.candidatePosition.peek().litValue,
          dut.io.out.bits.offset.peek().litValue,
          dut.io.out.bits.matched.peek().litToBoolean
        )
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
      assert(cycles < 100)
    }
    observed.toSeq
  }

  it should "find exact repeated windows and reject candidates beyond the configured offset" in {
    test(new LzFourByteCandidateTable(tableEntries = 8)) { dut =>
      val word = BigInt("64636261", 16)
      configure(dut, frameId = 7, maxOffset = 8)
      val first = runWindows(dut, Seq(word -> 0, word -> 4, word -> 100))
      assert(!first(0).matched)
      assert(first(1) == Candidate(4, 0, 4, matched = true))
      assert(!first(2).matched)

      configure(dut, frameId = 8, maxOffset = 8)
      val afterClear = runWindows(dut, Seq(word -> 0))
      assert(!afterClear.head.matched)
    }
  }

  it should "reject a zero maximum offset before accepting windows" in {
    test(new LzFourByteCandidateTable(tableEntries = 8)) { dut =>
      dut.io.cfg.bits.frameId.poke(9.U)
      dut.io.cfg.bits.maxOffset.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.in.ready.expect(false.B)
    }
  }

  it should "replace a hash collision but only match the exact stored word" in {
    test(new LzFourByteCandidateTable(tableEntries = 8)) { dut =>
      val mask = BigInt("ffffffff", 16)
      def hash(word: BigInt): Int =
        (((word * BigInt("9e3779b1", 16)) & mask) >> 29).toInt

      val base = BigInt("03020100", 16)
      val collision = (BigInt(1) until BigInt(1000))
        .find(word => word != base && hash(word) == hash(base)).get
      configure(dut, frameId = 10, maxOffset = 8)
      val observed = runWindows(dut, Seq(base -> 0, collision -> 1, collision -> 5))
      assert(!observed(0).matched)
      assert(!observed(1).matched)
      assert(observed(2) == Candidate(5, 1, 4, matched = true))
    }
  }
}
