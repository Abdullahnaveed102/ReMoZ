/*
 * ReMoZ | snappy | SnappyRecordAdapterSpec
 *
 * - Select COPY_1 and split long matches into at most 64 bytes.
 * - Split literal records and preserve copy semantics under stalls.
 */

package modularhwcomp.formats.snappy

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies the policy-only boundary between shared LZ tokens and Snappy tags. */
class SnappyTokenRecordAdapterSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SnappyTokenRecordAdapter"

  private def packed(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (byte, index)) => value | (BigInt(byte) << (8 * index))
    }

  it should "select COPY_1 and split long matches into at most 64 bytes" in {
    test(new SnappyTokenRecordAdapter(8, 64)) { dut =>
      pokeCommand(dut.io.cfg.bits, 41, 3, 156)
      dut.io.cfg.bits.inputCountKnown.poke(true.B)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      final case class Token(
          literal: Vector[Int] = Vector.empty,
          offset: Int = 0,
          length: Int = 0,
          end: Boolean = false
      )
      val tokens = Seq(
        Token("abcdefgh".map(_.toInt).toVector),
        Token(offset = 4, length = 8),
        Token(offset = 8, length = 140, end = true)
      )
      val random = new Random(0x534e0501L)
      val observed =
        ArrayBuffer.empty[(BigInt, Int, Int, Int, Boolean, Boolean)]
      var sent = 0
      var cycles = 0
      while (!observed.lastOption.exists(_._6) && cycles < 1000) {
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
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke(token.end.B)
        } else dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += ((
            dut.io.out.bits.kind.peek().litValue,
            dut.io.out.bits.literalLength.peek().litValue.toInt,
            dut.io.out.bits.offset.peek().litValue.toInt,
            dut.io.out.bits.copyLength.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inFire) sent += 1
        cycles += 1
      }
      assert(sent == tokens.size && cycles < 1000)
      assert(observed.map(item => (item._1, item._2, item._3, item._4)) ==
        Seq(
          (SnappyRecordKind.Literal.litValue, 8, 0, 0),
          (SnappyRecordKind.Copy1.litValue, 0, 4, 8),
          (SnappyRecordKind.Copy2.litValue, 0, 8, 64),
          (SnappyRecordKind.Copy2.litValue, 0, 8, 64),
          (SnappyRecordKind.Copy2.litValue, 0, 8, 12)
        ))
      assert(observed.head._5 && observed.last._6)
      dut.io.error.valid.expect(false.B)
    }
  }
}

class SnappyRecordTokenExpanderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SnappyRecordTokenExpander"

  private def packed(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (byte, index)) => value | (BigInt(byte) << (8 * index))
    }

  it should "split literal records and preserve copy semantics under stalls" in {
    test(new SnappyRecordTokenExpander(32, 4)) { dut =>
      pokeCommand(dut.io.cfg.bits, 42, 2, 25)
      dut.io.cfg.bits.inputCountKnown.poke(false.B)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val literal = (1 to 17).toVector
      val random = new Random(0x534e0502L)
      val lengths = ArrayBuffer.empty[(BigInt, Int, Int, Int, Boolean, Boolean)]
      var sent = 0
      var cycles = 0
      while (!lengths.lastOption.exists(_._6) && cycles < 500) {
        dut.io.in.valid.poke((sent < 2).B)
        if (sent == 0) {
          dut.io.in.bits.kind.poke(SnappyRecordKind.Literal)
          dut.io.in.bits.literalData.poke(packed(literal).U)
          dut.io.in.bits.literalLength.poke(literal.size.U)
          dut.io.in.bits.offset.poke(0.U)
          dut.io.in.bits.copyLength.poke(0.U)
          dut.io.in.bits.frameStart.poke(true.B)
          dut.io.in.bits.frameEnd.poke(false.B)
        } else {
          dut.io.in.bits.kind.poke(SnappyRecordKind.Copy1)
          dut.io.in.bits.literalData.poke(0.U)
          dut.io.in.bits.literalLength.poke(0.U)
          dut.io.in.bits.offset.poke(4.U)
          dut.io.in.bits.copyLength.poke(8.U)
          dut.io.in.bits.frameStart.poke(false.B)
          dut.io.in.bits.frameEnd.poke(true.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          lengths += ((
            dut.io.out.bits.kind.peek().litValue,
            dut.io.out.bits.literalLength.peek().litValue.toInt,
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
      assert(sent == 2 && cycles < 500)
      assert(lengths.map(item => (item._1, item._2, item._3, item._4)) ==
        Seq(
          (LzTokenKind.Literal.litValue, 4, 0, 0),
          (LzTokenKind.Literal.litValue, 4, 0, 0),
          (LzTokenKind.Literal.litValue, 4, 0, 0),
          (LzTokenKind.Literal.litValue, 4, 0, 0),
          (LzTokenKind.Literal.litValue, 1, 0, 0),
          (LzTokenKind.Match.litValue, 0, 4, 8)
        ))
      assert(lengths.head._5 && lengths.last._6)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "reject COPY_1 lengths outside its physical range" in {
    test(new SnappyRecordTokenExpander(32, 4)) { dut =>
      pokeCommand(dut.io.cfg.bits, 43, 1, 12)
      dut.io.cfg.bits.inputCountKnown.poke(false.B)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.kind.poke(SnappyRecordKind.Copy1)
      dut.io.in.bits.literalData.poke(0.U)
      dut.io.in.bits.literalLength.poke(0.U)
      dut.io.in.bits.offset.poke(1.U)
      dut.io.in.bits.copyLength.poke(12.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
    }
  }
}
