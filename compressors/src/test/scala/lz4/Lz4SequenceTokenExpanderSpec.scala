/*
 * ReMoZ | lz4 | Lz4SequenceTokenExpanderSpec
 *
 * - Split literals and preserve sequence/frame boundaries.
 * - Consume an empty terminal sequence without inventing a token.
 */

package modularhwcomp.formats.lz4

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Verifies bounded literal splitting and match preservation for shared replay. */
class Lz4SequenceTokenExpanderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4SequenceTokenExpander"

  private def packed(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (byte, index)) => value | (BigInt(byte) << (8 * index))
    }

  it should "split literals and preserve sequence/frame boundaries" in {
    test(new Lz4SequenceTokenExpander(
      32, 8, registerInputValidation = true)) { dut =>
      val first = (0 until 15).map(index => index + 1)
      val last = Seq(90, 91, 92)
      pokeCommand(dut.io.cfg.bits, 1, inputItems = 2, sourceItems = 23)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val observed =
        ArrayBuffer.empty[(Boolean, Vector[Int], Int, Int, Boolean, Boolean)]
      var sent = 0
      var cycles = 0
      while (observed.size < 4 && cycles < 300) {
        if (sent < 2) {
          val literals = if (sent == 0) first else last
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.literalData.poke(packed(literals).U)
          dut.io.in.bits.literalLength.poke(literals.size.U)
          dut.io.in.bits.hasMatch.poke((sent == 0).B)
          dut.io.in.bits.offset.poke((if (sent == 0) 5 else 0).U)
          dut.io.in.bits.matchLength.poke((if (sent == 0) 5 else 0).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == 1).B)
        } else dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke((cycles % 3 != 1).B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          val literal =
            dut.io.out.bits.kind.peek().litValue == LzTokenKind.Literal.litValue
          val length = dut.io.out.bits.literalLength.peek().litValue.toInt
          val data = dut.io.out.bits.literalData.peek().litValue
          observed += ((
            literal,
            (0 until length).map(index =>
              ((data >> (8 * index)) & 0xff).toInt).toVector,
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

      assert(sent == 2 && cycles < 300)
      assert(observed.toSeq == Seq(
        (true, first.take(8).toVector, 0, 0, true, false),
        (true, first.drop(8).toVector, 0, 0, false, false),
        (false, Vector.empty, 5, 5, false, false),
        (true, last.toVector, 0, 0, false, true)
      ))
    }
  }

  it should "consume an empty terminal sequence without inventing a token" in {
    test(new Lz4SequenceTokenExpander(32, 8)) { dut =>
      pokeCommand(dut.io.cfg.bits, 2, inputItems = 1, sourceItems = 0)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.literalData.poke(0.U)
      dut.io.in.bits.literalLength.poke(0.U)
      dut.io.in.bits.hasMatch.poke(false.B)
      dut.io.in.bits.offset.poke(0.U)
      dut.io.in.bits.matchLength.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
