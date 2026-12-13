/*
 * ReMoZ | shared / lz | LzFourByteCandidateTableBlockRamSpec
 *
 * - Match repeated words and reject distant candidates.
 * - Replace collisions and isolate repeated frame identifiers.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

private final case class BlockRamCandidate(
    position: BigInt,
    reference: BigInt,
    offset: BigInt,
    matched: Boolean
)

/** Verifies RAM startup, exact matches, collisions, frame epochs, and stalls. */
class LzFourByteCandidateTableBlockRamSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzFourByteCandidateTableBlockRam"

  private def configure(
      dut: LzFourByteCandidateTableBlockRam,
      frameId: Int,
      maxOffset: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.maxOffset.poke(maxOffset.U)
    dut.io.cfg.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean) {
      dut.clock.step()
      cycles += 1
      assert(cycles < 100)
    }
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def runWindows(
      dut: LzFourByteCandidateTableBlockRam,
      windows: Seq[(BigInt, Int)]
  ): Seq[BlockRamCandidate] = {
    val observed = ArrayBuffer.empty[BlockRamCandidate]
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
      dut.io.out.ready.poke((cycles % 3 != 1).B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        observed += BlockRamCandidate(
          dut.io.out.bits.position.peek().litValue,
          dut.io.out.bits.candidatePosition.peek().litValue,
          dut.io.out.bits.offset.peek().litValue,
          dut.io.out.bits.matched.peek().litToBoolean
        )
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
      assert(cycles < 300)
    }
    observed.toSeq
  }

  it should "match repeated words and reject distant candidates" in {
    test(new LzFourByteCandidateTableBlockRam(tableEntries = 8))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val word = BigInt("64636261", 16)
      configure(dut, frameId = 7, maxOffset = 8)
      val observed = runWindows(dut, Seq(word -> 0, word -> 4, word -> 100))
      assert(!observed(0).matched)
      assert(observed(1) == BlockRamCandidate(4, 0, 4, matched = true))
      assert(!observed(2).matched)
    }
  }

  it should "replace collisions and isolate repeated frame identifiers" in {
    test(new LzFourByteCandidateTableBlockRam(tableEntries = 8))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val mask = BigInt("ffffffff", 16)
      def hash(word: BigInt): Int =
        (((word * BigInt("9e3779b1", 16)) & mask) >> 29).toInt

      val base = BigInt("03020100", 16)
      val collision = (BigInt(1) until BigInt(1000))
        .find(word => word != base && hash(word) == hash(base)).get
      configure(dut, frameId = 10, maxOffset = 8)
      val first = runWindows(dut, Seq(base -> 0, collision -> 1, collision -> 5))
      assert(!first(0).matched)
      assert(!first(1).matched)
      assert(first(2) == BlockRamCandidate(5, 1, 4, matched = true))

      // Reusing a protocol frame ID must not reactivate an older RAM entry.
      configure(dut, frameId = 10, maxOffset = 8)
      val next = runWindows(dut, Seq(collision -> 0))
      assert(!next.head.matched)
    }
  }

  it should "rescrub safely when the epoch counter wraps" in {
    test(new LzFourByteCandidateTableBlockRam(
      tableEntries = 8, epochBits = 2
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val word = BigInt("44332211", 16)
      (0 until 5).foreach { index =>
        // Four configurations force the two-bit epoch through its wrap path.
        configure(dut, frameId = 20 + index, maxOffset = 8)
        val observed = runWindows(dut, Seq(word -> 0, word -> 4))
        assert(!observed.head.matched)
        assert(observed(1) ==
          BlockRamCandidate(4, 0, 4, matched = true))
      }
    }
  }

  it should "reject invalid configuration and non-monotonic windows" in {
    test(new LzFourByteCandidateTableBlockRam(tableEntries = 8))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.bits.frameId.poke(11.U)
      dut.io.cfg.bits.maxOffset.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.cfg.valid.poke(false.B)

      configure(dut, frameId = 12, maxOffset = 8)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.word.poke(1.U)
      dut.io.in.bits.position.poke(4.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.clock.step()
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.in.bits.word.poke(2.U)
      dut.io.in.bits.position.poke(4.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.in.ready.expect(false.B)
    }
  }

  it should "preserve match semantics with the direct-hash II=3 recipe" in {
    test(new LzFourByteCandidateTableBlockRam(
      tableEntries = 8, useRegisteredHashAddress = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val word = BigInt("64636261", 16)
      configure(dut, frameId = 30, maxOffset = 8)
      val observed = runWindows(dut, Seq(word -> 0, word -> 4, word -> 100))
      assert(!observed.head.matched)
      assert(observed(1) ==
        BlockRamCandidate(4, 0, 4, matched = true))
      assert(!observed(2).matched)
    }
  }
  it should "prioritize a malformed chained request over response reuse" in {
    test(new LzFourByteCandidateTableBlockRam(tableEntries = 8))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      configure(dut, frameId = 31, maxOffset = 8)
      dut.io.out.ready.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.word.poke(BigInt("64636261", 16).U)
      dut.io.in.bits.position.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()

      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.word.poke(BigInt("78787878", 16).U)
      dut.io.in.bits.position.poke(0.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.in.ready.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

}
