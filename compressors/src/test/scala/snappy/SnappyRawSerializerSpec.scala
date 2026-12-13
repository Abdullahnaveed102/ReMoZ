/*
 * ReMoZ | snappy | SnappyRawSerializerSpec
 *
 * - Match independent bytes for every COPY form under stalls.
 * - Emit long literal metadata and a multi-byte source varint.
 */

package modularhwcomp.formats.snappy

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand
import modularhwcomp.testutil.SnappyGolden
import modularhwcomp.testutil.SnappyGolden.{Copy, Literal, Record}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks exact standard raw Snappy tags, varints, markers, and output stalls. */
class SnappyRawSerializerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SnappyRawSerializer"

  private def packed(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (byte, index)) => value | (BigInt(byte) << (8 * index))
    }

  private def run(
      dut: SnappyRawSerializer,
      records: Seq[Record]
  ): Vector[(Int, Boolean, Boolean)] = {
    val sourceBytes = records.map(_.decodedBytes).sum
    pokeCommand(dut.io.cfg.bits, 31, records.size, sourceBytes)
    dut.io.cfg.valid.poke(true.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val random = new Random(0x534e0100L + records.size)
    val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
    var sent = 0
    var cycles = 0
    var ended = false
    while (!ended && cycles < 4000) {
      if (sent < records.size) {
        dut.io.in.valid.poke(true.B)
        records(sent) match {
          case Literal(bytes) =>
            dut.io.in.bits.kind.poke(SnappyRecordKind.Literal)
            dut.io.in.bits.literalData.poke(packed(bytes).U)
            dut.io.in.bits.literalLength.poke(bytes.size.U)
            dut.io.in.bits.offset.poke(0.U)
            dut.io.in.bits.copyLength.poke(0.U)
          case Copy(kind, offset, length) =>
            dut.io.in.bits.kind.poke(kind match {
              case 1 => SnappyRecordKind.Copy1
              case 2 => SnappyRecordKind.Copy2
              case 3 => SnappyRecordKind.Copy4
            })
            dut.io.in.bits.literalData.poke(0.U)
            dut.io.in.bits.literalLength.poke(0.U)
            dut.io.in.bits.offset.poke(offset.U)
            dut.io.in.bits.copyLength.poke(length.U)
        }
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == records.size - 1).B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val item = (
          dut.io.out.bits.data.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )
        observed += item
        ended = item._3
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(sent == records.size && ended && cycles < 4000)
    observed.toVector
  }

  it should "match independent bytes for every COPY form under stalls" in {
    test(new SnappyRawSerializer(64)) { dut =>
      val records = Seq(
        Literal("abcdefgh".map(_.toInt).toVector),
        Copy(1, offset = 4, length = 8),
        Copy(2, offset = 8, length = 12),
        Copy(3, offset = 8, length = 4)
      )
      val observed = run(dut, records)
      assert(observed.map(_._1) == SnappyGolden.encodeRaw(records))
      assert(observed.head._2 && observed.count(_._2) == 1)
      assert(observed.last._3 && observed.count(_._3) == 1)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "emit long literal metadata and a multi-byte source varint" in {
    test(new SnappyRawSerializer(64)) { dut =>
      val literal = Literal((0 until 64).map(index => index ^ 0x5a).toVector)
      val records = Seq(
        literal,
        Copy(2, offset = 1, length = 64),
        Copy(2, offset = 1, length = 2)
      )
      val observed = run(dut, records).map(_._1)
      assert(observed == SnappyGolden.encodeRaw(records))
      assert(observed.take(2) == Vector(0x82, 0x01))
      assert(observed(2) == 0xf0 && observed(3) == 63)
    }
  }

  it should "encode the empty raw stream as one zero varint" in {
    test(new SnappyRawSerializer(64)) { dut =>
      val observed = run(dut, Seq.empty)
      assert(observed == Vector((0, true, true)))
    }
  }
}
