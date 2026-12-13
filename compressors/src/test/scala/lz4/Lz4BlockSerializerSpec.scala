/*
 * ReMoZ | lz4 | Lz4BlockSerializerSpec
 *
 * - Match independent golden bytes for matches and final literals.
 * - Emit mandatory zero terminators for exact extension thresholds.
 */

package modularhwcomp.formats.lz4

import chisel3._
import chiseltest._
import modularhwcomp.testutil.Lz4Golden
import modularhwcomp.testutil.Lz4Golden.Sequence
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks exact raw LZ4 bytes, extension coding, markers, and output stalls. */
class Lz4BlockSerializerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4BlockSerializer"

  private def packed(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (byte, index)) => value | (BigInt(byte) << (8 * index))
    }

  private def run(
      dut: Lz4BlockSerializer,
      sequences: Seq[Sequence]
  ): Vector[(Int, Boolean, Boolean)] = {
    val random = new Random(0x4c340100L + sequences.size)
    val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
    var sent = 0
    var cycles = 0
    var ended = false
    while (!ended && cycles < 2000) {
      if (sent < sequences.size) {
        val sequence = sequences(sent)
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.literalData.poke(packed(sequence.literals).U)
        dut.io.in.bits.literalLength.poke(sequence.literals.size.U)
        dut.io.in.bits.hasMatch.poke((sequence.matchLength != 0).B)
        dut.io.in.bits.offset.poke(sequence.offset.U)
        dut.io.in.bits.matchLength.poke(sequence.matchLength.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == sequences.size - 1).B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val beat = (
          dut.io.out.bits.data.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )
        observed += beat
        ended = beat._3
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(sent == sequences.size && ended && cycles < 2000)
    observed.toVector
  }

  it should "match independent golden bytes for matches and final literals" in {
    test(new Lz4BlockSerializer(64)) { dut =>
      val sequences = Seq(
        Sequence("abcd".map(_.toInt).toVector, offset = 4, matchLength = 8),
        Sequence("XYZ".map(_.toInt).toVector)
      )
      val observed = run(dut, sequences)
      assert(observed.map(_._1) == Lz4Golden.encodeBlock(sequences))
      assert(observed.head._2 && observed.count(_._2) == 1)
      assert(observed.last._3 && observed.count(_._3) == 1)
    }
  }

  it should "emit mandatory zero terminators for exact extension thresholds" in {
    test(new Lz4BlockSerializer(64)) { dut =>
      val literals = (0 until 15).map(index => (index * 13) & 0xff).toVector
      val sequences = Seq(
        Sequence(literals, offset = 1, matchLength = 19),
        Sequence(Vector(0xaa))
      )
      val expected = Lz4Golden.encodeBlock(sequences)
      val observed = run(dut, sequences).map(_._1)
      assert(observed == expected)
      assert(observed.head == 0xff)
      assert(observed(1) == 0)
      assert(observed(19) == 0)
    }
  }

  it should "encode an empty block as one zero token" in {
    test(new Lz4BlockSerializer(64)) { dut =>
      val observed = run(dut, Seq(Sequence(Vector.empty)))
      assert(observed == Vector((0, true, true)))
    }
  }
}
