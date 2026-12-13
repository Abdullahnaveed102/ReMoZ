/*
 * ReMoZ | lz4 | Lz4TokenSequenceAdapterSpec
 *
 * - Coalesce adjacent literals with the following match under stalls.
 * - Synthesize only the standard empty terminal sequence.
 */

package modularhwcomp.formats.lz4

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies the format boundary that joins shared literals to their LZ4 match. */
class Lz4TokenSequenceAdapterSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4TokenSequenceAdapter"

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

  it should "coalesce adjacent literals with the following match under stalls" in {
    test(new Lz4TokenSequenceAdapter(8, 16)) { dut =>
      val tokens = Seq(
        Token(Seq('a', 'b', 'c', 'd').map(_.toInt), start = true, end = false),
        Token(Seq('e', 'f', 'g').map(_.toInt), start = false, end = false),
        Token(offset = 4, length = 8, start = false, end = false),
        Token(Seq('T', 'A', 'I', 'L', '!').map(_.toInt),
          start = false, end = true)
      )
      pokeCommand(dut.io.cfg.bits, 1, tokens.size, 20)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val random = new Random(0x4c340001L)
      val observed = ArrayBuffer.empty[(Vector[Int], Int, Int, Boolean, Boolean)]
      var sent = 0
      var cycles = 0
      while (observed.size < 2 && cycles < 300) {
        if (sent < tokens.size) {
          val token = tokens(sent)
          val literal = token.literal.nonEmpty
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.kind.poke(
            if (literal) LzTokenKind.Literal else LzTokenKind.Match)
          dut.io.in.bits.literalData.poke(packed(token.literal).U)
          dut.io.in.bits.literalLength.poke(token.literal.size.U)
          dut.io.in.bits.offset.poke(token.offset.U)
          dut.io.in.bits.matchLength.poke(token.length.U)
          dut.io.in.bits.frameStart.poke(token.start.B)
          dut.io.in.bits.frameEnd.poke(token.end.B)
        } else dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          val length = dut.io.out.bits.literalLength.peek().litValue.toInt
          val data = dut.io.out.bits.literalData.peek().litValue
          val literal = (0 until length).map(index =>
            ((data >> (8 * index)) & 0xff).toInt).toVector
          observed += ((
            literal,
            dut.io.out.bits.offset.peek().litValue.toInt,
            dut.io.out.bits.matchLength.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inFire) sent += 1
        cycles += 1
      }

      assert(sent == tokens.size && cycles < 300)
      assert(observed.toSeq == Seq(
        (Vector('a', 'b', 'c', 'd', 'e', 'f', 'g').map(_.toInt),
          4, 8, true, false),
        (Vector('T', 'A', 'I', 'L', '!').map(_.toInt),
          0, 0, false, true)
      ))
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "synthesize only the standard empty terminal sequence" in {
    test(new Lz4TokenSequenceAdapter(4, 16)) { dut =>
      pokeCommand(dut.io.cfg.bits, 2, 0, 0)
      dut.io.cfg.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.literalLength.expect(0.U)
      dut.io.out.bits.hasMatch.expect(false.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
    }
  }

  it should "reject a literal run beyond its explicit bound and recover" in {
    test(new Lz4TokenSequenceAdapter(8, 8)) { dut =>
      pokeCommand(dut.io.cfg.bits, 3, 2, 10)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      Seq((0 until 6), (6 until 10)).zipWithIndex.foreach {
        case (bytes, index) =>
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.kind.poke(LzTokenKind.Literal)
          dut.io.in.bits.literalData.poke(packed(bytes).U)
          dut.io.in.bits.literalLength.poke(bytes.size.U)
          dut.io.in.bits.offset.poke(0.U)
          dut.io.in.bits.matchLength.poke(0.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == 1).B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
    }
  }
}
