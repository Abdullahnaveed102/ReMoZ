/*
 * ReMoZ | lz4 | Lz4BlockParserSpec
 *
 * - Recover independent sequences including both extension classes.
 * - Parse the canonical empty block.
 */

package modularhwcomp.formats.lz4

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.Lz4Golden
import modularhwcomp.testutil.Lz4Golden.Sequence
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exercises valid LZ4 sequences and rejection of unsafe/truncated blocks. */
class Lz4BlockParserSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4BlockParser"

  private def run(
      dut: Lz4BlockParser,
      payload: Seq[Int],
      expectedSequences: Int
  ): (Vector[(Vector[Int], Int, Int, Boolean, Boolean)], BigInt) = {
    require(payload.nonEmpty)
    val random = new Random(0x4c340200L + payload.size)
    val observed =
      ArrayBuffer.empty[(Vector[Int], Int, Int, Boolean, Boolean)]
    var sent = 0
    var status = BigInt(-1)
    var cycles = 0
    var ended = false
    while (!ended && status < 0 && cycles < 3000) {
      if (sent < payload.size) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(payload(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == payload.size - 1).B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val length = dut.io.out.bits.literalLength.peek().litValue.toInt
        val data = dut.io.out.bits.literalData.peek().litValue
        val literals = (0 until length).map(index =>
          ((data >> (8 * index)) & 0xff).toInt).toVector
        val item = (
          literals,
          dut.io.out.bits.offset.peek().litValue.toInt,
          dut.io.out.bits.matchLength.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )
        observed += item
        ended = item._5
      }
      if (dut.io.error.valid.peek().litToBoolean) {
        status = dut.io.error.bits.peek().litValue
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(sent == payload.size && cycles < 3000)
    if (expectedSequences >= 0 && status < 0) {
      assert(ended && observed.size == expectedSequences)
    }
    (observed.toVector, status)
  }

  it should "recover independent sequences including both extension classes" in {
    test(new Lz4BlockParser(64, 96, 64)) { dut =>
      val sequences = Seq(
        Sequence((0 until 15).map(index => index + 1).toVector,
          offset = 5, matchLength = 19),
        Sequence(Vector(9, 8, 7))
      )
      val result = run(dut, Lz4Golden.encodeBlock(sequences), 2)
      assert(result._2 < 0)
      assert(result._1 == Vector(
        ((0 until 15).map(index => index + 1).toVector,
          5, 19, true, false),
        (Vector(9, 8, 7), 0, 0, false, true)
      ))
    }
  }

  it should "parse the canonical empty block" in {
    test(new Lz4BlockParser(64, 96, 64)) { dut =>
      val result = run(dut, Vector(0), 1)
      assert(result._2 < 0)
      assert(result._1 == Vector((Vector.empty, 0, 0, true, true)))
    }
  }

  it should "reject zero offsets and unterminated length extensions" in {
    test(new Lz4BlockParser(64, 96, 64)) { dut =>
      val zeroOffset = run(dut, Vector(0x00, 0x00, 0x00), -1)
      assert(zeroOffset._2 == StreamStatus.InvalidOffset.litValue)

      val truncated = run(dut, Vector(0xf0), -1)
      assert(truncated._2 == StreamStatus.MalformedStream.litValue)
    }
  }

  it should "reject decoded output beyond its explicit capacity" in {
    test(new Lz4BlockParser(64, 96, 16)) { dut =>
      val payload = Lz4Golden.encodeBlock(Seq(
        Sequence((0 until 17).toVector)
      ))
      val result = run(dut, payload, -1)
      assert(result._2 == StreamStatus.CapacityExceeded.litValue)
    }
  }
}
