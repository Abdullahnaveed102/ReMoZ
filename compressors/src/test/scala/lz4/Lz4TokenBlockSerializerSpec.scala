/*
 * ReMoZ | lz4 | Lz4TokenBlockSerializerSpec
 *
 * - Coalesce tokens into exact RAM-backed LZ4 bytes under stalls.
 * - Emit mandatory zero extension terminators directly from tokens.
 */

package modularhwcomp.formats.lz4

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.{Lz4Golden, ProtocolTestUtils}
import modularhwcomp.testutil.Lz4Golden.Sequence
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact bytes, RAM replay, protocol failures, recovery, and output stalls. */
class Lz4TokenBlockSerializerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4TokenBlockSerializer"

  private final case class Token(
      literal: Seq[Int] = Seq.empty,
      offset: Int = 0,
      length: Int = 0,
      start: Boolean,
      end: Boolean
  )

  private def packed(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (byte, index)) => value | (BigInt(byte) << (8 * index))
    }

  private def pokeToken(
      dut: Lz4TokenBlockSerializer,
      token: Token
  ): Unit = {
    val isLiteral = token.literal.nonEmpty
    dut.io.in.bits.kind.poke(
      if (isLiteral) LzTokenKind.Literal else LzTokenKind.Match)
    dut.io.in.bits.literalData.poke(packed(token.literal).U)
    dut.io.in.bits.literalLength.poke(token.literal.size.U)
    dut.io.in.bits.offset.poke(token.offset.U)
    dut.io.in.bits.matchLength.poke(token.length.U)
    dut.io.in.bits.frameStart.poke(token.start.B)
    dut.io.in.bits.frameEnd.poke(token.end.B)
  }

  private def configure(
      dut: Lz4TokenBlockSerializer,
      frameId: Int,
      tokenCount: Int,
      sourceBytes: Int
  ): Unit = {
    ProtocolTestUtils.pokeCommand(
      dut.io.cfg.bits, frameId, tokenCount, sourceBytes)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def run(
      dut: Lz4TokenBlockSerializer,
      tokens: Seq[Token],
      seed: Long
  ): (Vector[(Int, Boolean, Boolean)], Int) = {
    val random = new Random(seed)
    val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
    var sent = 0
    var sequences = 0
    var ended = false
    var cycles = 0
    while (!ended && cycles < 4000) {
      if (sent < tokens.size && cycles % 5 != 1) {
        dut.io.in.valid.poke(true.B)
        pokeToken(dut, tokens(sent))
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.sequenceStarted.peek().litToBoolean) sequences += 1
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val beat = (
          dut.io.out.bits.data.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean)
        observed += beat
        ended = beat._3
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(sent == tokens.size && ended && cycles < 4000)
    (observed.toVector, sequences)
  }

  it should "coalesce tokens into exact RAM-backed LZ4 bytes under stalls" in {
    test(new Lz4TokenBlockSerializer(
      tokenLiteralBytes = 8,
      maxLiteralRunBytes = 64,
      useBlockRamLiteralStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val tokens = Seq(
        Token("abcd".map(_.toInt), start = true, end = false),
        Token("efg".map(_.toInt), start = false, end = false),
        Token(offset = 4, length = 8, start = false, end = false),
        Token("TAIL!".map(_.toInt), start = false, end = true))
      configure(dut, 1, tokens.size, sourceBytes = 20)
      val result = run(dut, tokens, 0x4c340600L)
      val expected = Lz4Golden.encodeBlock(Seq(
        Sequence("abcdefg".map(_.toInt).toVector, 4, 8),
        Sequence("TAIL!".map(_.toInt).toVector)))
      assert(result._1.map(_._1) == expected)
      assert(result._1.head._2 && result._1.count(_._2) == 1)
      assert(result._1.last._3 && result._1.count(_._3) == 1)
      assert(result._2 == 2)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "emit mandatory zero extension terminators directly from tokens" in {
    test(new Lz4TokenBlockSerializer(
      tokenLiteralBytes = 8,
      maxLiteralRunBytes = 64,
      useBlockRamLiteralStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val literals = (0 until 15).map(index => (index * 13) & 0xff).toVector
      val tokens = Seq(
        Token(literals.take(8), start = true, end = false),
        Token(literals.drop(8), start = false, end = false),
        Token(offset = 1, length = 19, start = false, end = false),
        Token(Seq(0xaa), start = false, end = true))
      configure(dut, 2, tokens.size, sourceBytes = 35)
      val observed = run(dut, tokens, 0x4c340601L)._1.map(_._1)
      val expected = Lz4Golden.encodeBlock(Seq(
        Sequence(literals, offset = 1, matchLength = 19),
        Sequence(Vector(0xaa))))
      assert(observed == expected)
      assert(observed.head == 0xff)
      assert(observed(1) == 0)
      assert(observed(19) == 0)
    }
  }

  it should "encode an empty frame as the standard zero token" in {
    test(new Lz4TokenBlockSerializer(8, 64, true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        configure(dut, 3, tokenCount = 0, sourceBytes = 0)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 20) {
          dut.clock.step()
          cycles += 1
        }
        dut.io.out.bits.data.expect(0.U)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(true.B)
        dut.io.sequenceStarted.expect(true.B)
        dut.clock.step()
        dut.io.cfg.ready.expect(true.B)
      }
  }

  it should "reject malformed tokens and accept a clean frame afterward" in {
    test(new Lz4TokenBlockSerializer(8, 64, true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        configure(dut, 4, tokenCount = 1, sourceBytes = 4)
        dut.io.out.ready.poke(true.B)
        dut.io.in.valid.poke(true.B)
        pokeToken(dut, Token(offset = 0, length = 4,
          start = true, end = true))
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.io.cfg.ready.expect(true.B)

        val recovery = Seq(
          Token(Seq(9, 8, 7), start = true, end = true))
        configure(dut, 5, recovery.size, sourceBytes = 3)
        val observed = run(dut, recovery, 0x4c340602L)._1.map(_._1)
        assert(observed == Lz4Golden.encodeBlock(
          Seq(Sequence(Vector(9, 8, 7)))))
      }
  }
}
