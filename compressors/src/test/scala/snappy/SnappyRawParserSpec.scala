/*
 * ReMoZ | snappy | SnappyRawParserSpec
 *
 * - Recover literals and all physical COPY forms.
 * - Parse a zero-length raw stream without synthesizing a record.
 */

package modularhwcomp.formats.snappy

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.SnappyGolden
import modularhwcomp.testutil.SnappyGolden.{Copy, Literal}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exercises valid Snappy records and rejection of unsafe/truncated streams. */
class SnappyRawParserSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SnappyRawParser"

  private final case class Parsed(
      kind: BigInt,
      literal: Vector[Int],
      offset: Long,
      length: Int,
      start: Boolean,
      end: Boolean
  )

  private def run(
      dut: SnappyRawParser,
      raw: Seq[Int]
  ): (Vector[Parsed], Option[(Long, Long)], BigInt) = {
    require(raw.nonEmpty)
    val random = new Random(0x534e0200L + raw.size)
    val observed = ArrayBuffer.empty[Parsed]
    var header: Option[Long] = None
    var done: Option[(Long, Long)] = None
    var status = BigInt(-1)
    var sent = 0
    var cycles = 0
    while (done.isEmpty && status < 0 && cycles < 5000) {
      if (sent < raw.size) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(raw(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == raw.size - 1).B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.header.ready.poke(random.nextBoolean().B)
      dut.io.out.ready.poke(random.nextBoolean().B)
      dut.io.done.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.header.valid.peek().litToBoolean &&
          dut.io.header.ready.peek().litToBoolean) {
        header = Some(dut.io.header.bits.sourceBytes.peek().litValue.toLong)
      }
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val literalLength =
          dut.io.out.bits.literalLength.peek().litValue.toInt
        val literalData = dut.io.out.bits.literalData.peek().litValue
        observed += Parsed(
          dut.io.out.bits.kind.peek().litValue,
          Vector.tabulate(literalLength)(index =>
            ((literalData >> (8 * index)) & 0xff).toInt),
          dut.io.out.bits.offset.peek().litValue.toLong,
          dut.io.out.bits.copyLength.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )
      }
      if (dut.io.done.valid.peek().litToBoolean &&
          dut.io.done.ready.peek().litToBoolean) {
        done = Some((
          dut.io.done.bits.sourceBytes.peek().litValue.toLong,
          dut.io.done.bits.recordCount.peek().litValue.toLong
        ))
      }
      if (dut.io.error.valid.peek().litToBoolean)
        status = dut.io.error.bits.peek().litValue

      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(sent == raw.size && cycles < 5000)
    if (status < 0) {
      assert(done.nonEmpty && header.contains(done.get._1))
    }
    (observed.toVector, done, status)
  }

  it should "recover literals and all physical COPY forms" in {
    test(new SnappyRawParser(64, 107, 64)) { dut =>
      val records = Seq(
        Literal("abcdefgh".map(_.toInt).toVector),
        Copy(1, 4, 8),
        Copy(2, 8, 12),
        Copy(3, 8, 4)
      )
      val result = run(dut, SnappyGolden.encodeRaw(records))
      assert(result._3 < 0, s"result=$result raw=${SnappyGolden.encodeRaw(records)}")
      assert(result._2.contains((32L, 4L)))
      assert(result._1.map(_.kind) == Vector(
        SnappyRecordKind.Literal.litValue,
        SnappyRecordKind.Copy1.litValue,
        SnappyRecordKind.Copy2.litValue,
        SnappyRecordKind.Copy4.litValue
      ))
      assert(result._1.head.literal ==
        "abcdefgh".map(_.toInt).toVector)
      assert(result._1.head.start && result._1.last.end)
      assert(result._1.tail.map(_.offset) == Vector(4L, 8L, 8L))
      assert(result._1.tail.map(_.length) == Vector(8, 12, 4))
    }
  }

  it should "parse a zero-length raw stream without synthesizing a record" in {
    test(new SnappyRawParser(64, 107, 64)) { dut =>
      val result = run(dut, Vector(0))
      assert(result._3 < 0)
      assert(result._1.isEmpty)
      assert(result._2.contains((0L, 0L)))
    }
  }

  it should "reject truncated and overflowing length varints" in {
    test(new SnappyRawParser(64, 107, 64)) { dut =>
      val truncated = run(dut, Vector(0x80))
      assert(truncated._3 == StreamStatus.MalformedStream.litValue)

      val overflow = run(dut, Vector(0xff, 0xff, 0xff, 0xff, 0x10))
      assert(overflow._3 == StreamStatus.MalformedStream.litValue)
    }
  }

  it should "reject zero offsets and exact-length disagreement" in {
    test(new SnappyRawParser(64, 107, 64)) { dut =>
      val zeroOffset = run(dut, Vector(1, 0x02, 0, 0))
      assert(zeroOffset._3 == StreamStatus.InvalidOffset.litValue)

      val trailing = run(dut, Vector(1, 0x00, 0x41, 0x00))
      assert(trailing._3 == StreamStatus.LengthMismatch.litValue)
    }
  }

  it should "enforce decoded and literal-storage capacities separately" in {
    test(new SnappyRawParser(32, 107, 64)) { dut =>
      val raw = SnappyGolden.encodeRaw(Seq(
        Literal((0 until 33).toVector)
      ))
      val result = run(dut, raw)
      assert(result._3 == StreamStatus.CapacityExceeded.litValue)
    }
  }
}
