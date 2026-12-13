/*
 * ReMoZ | shared / lz | LzHistoryReplaySpec
 *
 * - Replay offset-four and offset-one matches with overlap under stalls.
 * - Forward block-RAM overlaps and preserve circular wrap.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random
private final case class Token(
    literal: Seq[Int] = Seq.empty,
    offset: Int = 0,
    length: Int = 0,
    start: Boolean,
    end: Boolean
)


/** Exercises literal reconstruction, overlapping copies, bounds, and empty frames. */
class LzHistoryReplaySpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzHistoryReplay"


  private def pokeConfig(
      dut: LzHistoryReplay,
      frameId: Int,
      sourceBytes: Int,
      tokenCount: Int
  ): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(tokenCount.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(sourceBytes.U)
    dut.io.cfg.bits.elementBits.poke(8.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def literalData(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) { case (value, (byte, index)) =>
      value | (BigInt(byte) << (8 * index))
    }

  private def run(
      dut: LzHistoryReplay,
      frameId: Int,
      sourceBytes: Int,
      tokens: Seq[Token],
      expectedHandoffs: Option[Int] = None
  ): (Seq[Int], BigInt) = {
    pokeConfig(dut, frameId, sourceBytes, tokens.size)
    val random = new Random(0x4c5a0000L + frameId)
    val observed = ArrayBuffer.empty[Int]
    var sent = 0
    var cycles = 0
    var status = BigInt(-1)
    var handoffs = 0
    dut.io.result.ready.poke(true.B)

    while (status < 0 && cycles < 500) {
      if (sent < tokens.size) {
        val token = tokens(sent)
        val isLiteral = token.literal.nonEmpty
        dut.io.in.bits.kind.poke(
          if (isLiteral) LzTokenKind.Literal else LzTokenKind.Match)
        dut.io.in.bits.literalData.poke(literalData(token.literal).U)
        dut.io.in.bits.literalLength.poke(token.literal.size.U)
        dut.io.in.bits.offset.poke(token.offset.U)
        dut.io.in.bits.matchLength.poke(token.length.U)
        dut.io.in.bits.frameStart.poke(token.start.B)
        dut.io.in.bits.frameEnd.poke(token.end.B)
        dut.io.in.valid.poke(true.B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        observed += dut.io.out.bits.data.peek().litValue.toInt
        if (inFire) handoffs += 1
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        status = dut.io.result.bits.status.peek().litValue
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.inputItems.expect(sent.U)
        dut.io.result.bits.outputBytes(0).expect(observed.size.U)
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(cycles < 500)
    expectedHandoffs.foreach(n => assert(handoffs == n))
    (observed.toSeq, status)
  }

  for (ram <- Seq(false,true); overlap <- Seq(false,true)) {
    it should s"validate simultaneous handoffs and recover with RAM=$ram handoff=$overlap" in {
      test(new LzHistoryReplay(8,16,500,ram,overlap))
          .withAnnotations(if (ram) Seq(VerilatorBackendAnnotation) else Seq.empty) { dut =>
        def handoffs(n: Int) = Some(if (overlap) n else 0)
        val a = Token(Seq(0x41),start=true,end=false)
        val b = Token(Seq(0x42),start=false,end=false)
        // Offset equal to the exact number of committed bytes is legal.
        val good = run(dut,30,6,Seq(a,b,Token(offset=2,length=4,start=false,end=true)),handoffs(2))
        assert(good==(Seq(65,66,65,66,65,66),StreamStatus.Success.litValue))
        val impossible = run(dut,31,6,Seq(a,b,Token(offset=3,length=4,start=false,end=true)),handoffs(2))
        assert(impossible==(Seq(65,66),StreamStatus.InvalidOffset.litValue))
        val wrongEnd = run(dut,32,3,Seq(a,Token(Seq(66),start=false,end=true)),handoffs(1))
        assert(wrongEnd==(Seq(65),StreamStatus.LengthMismatch.litValue))
        val recover = run(dut,33,33,Seq(a,Token(offset=1,length=32,start=false,end=true)),handoffs(1))
        assert(recover==(Seq.fill(33)(65),StreamStatus.Success.litValue))
      }
    }
  }

  it should "replay offset-four and offset-one matches with overlap under stalls" in {
    test(new LzHistoryReplay(maxLiteralBytes = 8, historyBytes = 64)) { dut =>
      val first = run(dut, 1, 12, Seq(
        Token(Seq('a', 'b', 'c', 'd').map(_.toInt), start = true, end = false),
        Token(offset = 4, length = 8, start = false, end = true)
      ))
      assert(first._1 == "abcdabcdabcd".getBytes("US-ASCII").map(_ & 0xff).toSeq)
      assert(first._2 == StreamStatus.Success.litValue)

      val second = run(dut, 2, 8, Seq(
        Token(Seq('Z'.toInt), start = true, end = false),
        Token(offset = 1, length = 7, start = false, end = true)
      ))
      assert(second._1 == Seq.fill(8)('Z'.toInt))
      assert(second._2 == StreamStatus.Success.litValue)
    }
  }

  it should "forward block-RAM overlaps and preserve circular wrap" in {
    test(new LzHistoryReplay(
      maxLiteralBytes = 8,
      historyBytes = 16,
      useBlockRamHistory = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val overlap = run(dut, 8, 8, Seq(
        Token(Seq('Z'.toInt), start = true, end = false),
        Token(offset = 1, length = 7, start = false, end = true)
      ))
      assert(overlap._1 == Seq.fill(8)('Z'.toInt))
      assert(overlap._2 == StreamStatus.Success.litValue)

      val seed = "abcdefgh".getBytes("US-ASCII").map(_ & 0xff).toSeq
      val wrapped = run(dut, 9, 32, Seq(
        Token(seed, start = true, end = false),
        Token(offset = 8, length = 24, start = false, end = true)
      ))
      assert(wrapped._1 == Seq.fill(4)(seed).flatten)
      assert(wrapped._2 == StreamStatus.Success.litValue)

      val fullWindowSeed =
        "abcdefghijklmnop".getBytes("US-ASCII").map(_ & 0xff).toSeq
      val fullWindow = run(dut, 10, 32, Seq(
        Token(fullWindowSeed.take(8), start = true, end = false),
        Token(fullWindowSeed.drop(8), start = false, end = false),
        Token(offset = 16, length = 16, start = false, end = true)
      ))
      assert(fullWindow._1 == fullWindowSeed ++ fullWindowSeed)
      assert(fullWindow._2 == StreamStatus.Success.litValue)
    }
  }

  it should "return InvalidOffset before reading unavailable history" in {
    test(new LzHistoryReplay(maxLiteralBytes = 8, historyBytes = 64)) { dut =>
      val result = run(dut, 3, 5, Seq(
        Token(Seq('A'.toInt), start = true, end = false),
        Token(offset = 2, length = 4, start = false, end = true)
      ))
      assert(result._1 == Seq('A'.toInt))
      assert(result._2 == StreamStatus.InvalidOffset.litValue)
    }
  }

  it should "complete a known empty frame without accepting a token" in {
    test(new LzHistoryReplay(maxLiteralBytes = 8, historyBytes = 64)) { dut =>
      pokeConfig(dut, frameId = 4, sourceBytes = 0, tokenCount = 0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputBytes(0).expect(0.U)
    }
  }

  it should "preserve overlap while the circular history pointer wraps" in {
    test(new LzHistoryReplay(maxLiteralBytes = 8, historyBytes = 16)) { dut =>
      val seed = "abcdefgh".getBytes("US-ASCII").map(_ & 0xff).toSeq
      val result = run(dut, 5, 32, Seq(
        Token(seed, start = true, end = false),
        Token(offset = 8, length = 24, start = false, end = true)
      ))
      assert(result._1 == Seq.fill(4)(seed).flatten)
      assert(result._2 == StreamStatus.Success.litValue)
    }
  }

  it should "reject noncanonical literal padding and inconsistent final markers" in {
    test(new LzHistoryReplay(maxLiteralBytes = 8, historyBytes = 64)) { dut =>
      pokeConfig(dut, frameId = 6, sourceBytes = 1, tokenCount = 1)
      dut.io.result.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.kind.poke(LzTokenKind.Literal)
      dut.io.in.bits.literalData.poke("h4241".U)
      dut.io.in.bits.literalLength.poke(1.U)
      dut.io.in.bits.offset.poke(0.U)
      dut.io.in.bits.matchLength.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)

      dut.clock.step()
      val markerResult = run(dut, 7, 1, Seq(
        Token(Seq('Q'.toInt), start = true, end = false)
      ))
      assert(markerResult._1.isEmpty)
      assert(markerResult._2 == StreamStatus.LengthMismatch.litValue)
    }
  }
}
