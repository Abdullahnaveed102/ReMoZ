/*
 * ReMoZ | shared / lz | LzSequenceSchedulerSpec
 *
 * - Place literal gaps and the final tail around a match.
 * - End on a match and split a literal-only frame exactly.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

private final case class SequenceEvent(
    position: Int,
    offset: Int,
    length: Int,
    matched: Boolean,
    last: Boolean
)

private final case class ObservedSequenceToken(
    literal: Seq[Int],
    offset: Int,
    length: Int,
    start: Boolean,
    end: Boolean
)

/** Exercises literal gaps, consecutive matches, final tails, and canonical errors. */
class LzSequenceSchedulerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzSequenceScheduler"

  private def configure(
      dut: LzSequenceScheduler,
      frameId: Int,
      sourceBytes: Int
  ): Unit = {
    dut.io.sourceReadValid.poke(true.B)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sourceBytes.poke(sourceBytes.U)
    dut.io.cfg.bits.maxOffset.poke(64.U)
    dut.io.cfg.bits.searchLookaheadBytes.poke(4.U)
    dut.io.cfg.bits.reservedTailBytes.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def run(
      dut: LzSequenceScheduler,
      frameId: Int,
      source: Seq[Int],
      events: Seq[SequenceEvent]
  ): (Seq[ObservedSequenceToken], Int) = {
    configure(dut, frameId, source.size)
    val random = new Random(0x4c5a2000L + frameId)
    val observed = ArrayBuffer.empty[ObservedSequenceToken]
    var sent = 0
    var done = false
    var tokenCount = -1
    var cycles = 0
    dut.io.done.ready.poke(true.B)

    while (!done && cycles < 1000) {
      val address = dut.io.sourceReadAddress.peek().litValue.toInt
      dut.io.sourceReadData.poke(
        (if (address < source.size) source(address) else 0).U)

      if (sent < events.size) {
        val event = events(sent)
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.position.poke(event.position.U)
        dut.io.in.bits.offset.poke(event.offset.U)
        dut.io.in.bits.length.poke(event.length.U)
        dut.io.in.bits.matched.poke(event.matched.B)
        dut.io.in.bits.lastDecision.poke(event.last.B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inputFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val isLiteral = dut.io.out.bits.kind.peek().litValue ==
          LzTokenKind.Literal.litValue
        val length = if (isLiteral) {
          dut.io.out.bits.literalLength.peek().litValue.toInt
        } else {
          dut.io.out.bits.matchLength.peek().litValue.toInt
        }
        val literal = if (isLiteral) {
          val payload = dut.io.out.bits.literalData.peek().litValue
          (0 until length).map(index =>
            ((payload >> (8 * index)) & 0xff).toInt)
        } else Seq.empty
        observed += ObservedSequenceToken(
          literal,
          dut.io.out.bits.offset.peek().litValue.toInt,
          if (isLiteral) 0 else length,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )
      }
      if (dut.io.done.valid.peek().litToBoolean) {
        dut.io.done.bits.frameId.expect(frameId.U)
        tokenCount = dut.io.done.bits.tokenCount.peek().litValue.toInt
        done = true
      }
      dut.clock.step()
      if (inputFire) sent += 1
      cycles += 1
    }

    assert(done && sent == events.size && cycles < 1000)
    assert(tokenCount == observed.size)
    (observed.toSeq, tokenCount)
  }

  it should "place literal gaps and the final tail around a match" in {
    test(new LzSequenceScheduler(
      maxFrameBytes = 32, maxLiteralBytes = 4, minMatchLength = 4
    )) { dut =>
      val source = "abcdabcdXYZ".getBytes("US-ASCII").map(_ & 0xff).toSeq
      val result = run(dut, frameId = 1, source = source, events = Seq(
        SequenceEvent(4, 4, 4, matched = true, last = false),
        SequenceEvent(source.size, 0, 0, matched = false, last = true)
      ))._1
      assert(result == Seq(
        ObservedSequenceToken("abcd".map(_.toInt), 0, 0,
          start = true, end = false),
        ObservedSequenceToken(Seq.empty, 4, 4,
          start = false, end = false),
        ObservedSequenceToken("XYZ".map(_.toInt), 0, 0,
          start = false, end = true)
      ))
    }
  }

  it should "end on a match and split a literal-only frame exactly" in {
    test(new LzSequenceScheduler(
      maxFrameBytes = 32, maxLiteralBytes = 4, minMatchLength = 4
    )) { dut =>
      val repeated = Seq.fill(8)('A'.toInt)
      val matchTokens = run(dut, frameId = 2, source = repeated, events = Seq(
        SequenceEvent(1, 1, 7, matched = true, last = true)
      ))._1
      assert(matchTokens == Seq(
        ObservedSequenceToken(Seq('A'.toInt), 0, 0,
          start = true, end = false),
        ObservedSequenceToken(Seq.empty, 1, 7,
          start = false, end = true)
      ))

      val literals = (0 until 11).map(index => 0x40 + index)
      val literalTokens = run(dut, frameId = 3, source = literals, events = Seq(
        SequenceEvent(literals.size, 0, 0, matched = false, last = true)
      ))._1
      assert(literalTokens.map(_.literal) ==
        Seq(literals.take(4), literals.slice(4, 8), literals.drop(8)))
      assert(literalTokens.head.start)
      assert(literalTokens.last.end)
      assert(literalTokens.dropRight(1).forall(token => !token.end))
    }
  }

  it should "reject a source-ending match that is not declared final" in {
    test(new LzSequenceScheduler(
      maxFrameBytes = 32, maxLiteralBytes = 4, minMatchLength = 4
    )) { dut =>
      configure(dut, frameId = 4, sourceBytes = 8)
      dut.io.sourceReadData.poke(0.U)
      dut.io.out.ready.poke(true.B)
      dut.io.done.ready.poke(true.B)
      dut.io.in.bits.position.poke(1.U)
      dut.io.in.bits.offset.poke(1.U)
      dut.io.in.bits.length.poke(7.U)
      dut.io.in.bits.matched.poke(true.B)
      dut.io.in.bits.lastDecision.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
    }
  }
}
