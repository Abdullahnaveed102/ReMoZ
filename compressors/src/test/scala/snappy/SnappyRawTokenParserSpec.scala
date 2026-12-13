/*
 * ReMoZ | snappy | SnappyRawTokenParserSpec
 *
 * - Split extended literals and preserve every COPY form.
 * - Decode a long literal length form and an empty raw stream.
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

/** Verifies direct validated Snappy raw conversion into shared-LZ tokens. */
class SnappyRawTokenParserSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SnappyRawTokenParser"

  private case class ObservedToken(
      literal: Boolean,
      bytes: Vector[Int],
      offset: Long,
      length: Int,
      start: Boolean,
      end: Boolean)

  private def run(
      dut: SnappyRawTokenParser,
      raw: Seq[Int]
  ): (Vector[ObservedToken], Option[(Long, Long)], BigInt) = {
    require(raw.nonEmpty)
    val random = new Random(0x534e0500L + raw.size)
    val observed = ArrayBuffer.empty[ObservedToken]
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
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.header.ready.poke(random.nextBoolean().B)
      dut.io.out.ready.poke((cycles % 4 != 1).B)
      dut.io.done.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.header.valid.peek().litToBoolean &&
          dut.io.header.ready.peek().litToBoolean) {
        header = Some(dut.io.header.bits.sourceBytes.peek().litValue.toLong)
      }
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val literal =
          dut.io.out.bits.kind.peek().litValue == LzTokenKind.Literal.litValue
        val literalLength =
          dut.io.out.bits.literalLength.peek().litValue.toInt
        val literalData = dut.io.out.bits.literalData.peek().litValue
        observed += ObservedToken(
          literal,
          Vector.tabulate(literalLength)(index =>
            ((literalData >> (8 * index)) & 0xff).toInt),
          dut.io.out.bits.offset.peek().litValue.toLong,
          dut.io.out.bits.matchLength.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean)
      }
      if (dut.io.done.valid.peek().litToBoolean &&
          dut.io.done.ready.peek().litToBoolean) {
        done = Some((
          dut.io.done.bits.sourceBytes.peek().litValue.toLong,
          dut.io.done.bits.recordCount.peek().litValue.toLong))
      }
      if (dut.io.error.valid.peek().litToBoolean) {
        status = dut.io.error.bits.peek().litValue
      }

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

  private def cyclesToCompletion(
      dut: SnappyRawTokenParser,
      raw: Seq[Int]
  ): Int = {
    var sent = 0
    var cycles = 0
    var completed = false
    dut.io.header.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    dut.io.done.ready.poke(true.B)
    while (!completed && cycles < 5000) {
      if (sent < raw.size) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(raw(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == raw.size - 1).B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      val accepted = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      assert(!dut.io.error.valid.peek().litToBoolean)
      completed = dut.io.done.valid.peek().litToBoolean
      dut.clock.step()
      if (accepted) sent += 1
      cycles += 1
    }
    assert(completed && sent == raw.size && cycles < 5000)
    cycles
  }

  it should "split extended literals and preserve every COPY form" in {
    test(new SnappyRawTokenParser(107, 64, 8)) { dut =>
      val literal = (0 until 17).map(_ + 1).toVector
      val records = Seq(
        Literal(literal),
        Copy(1, 4, 8),
        Copy(2, 8, 12),
        Copy(3, 8, 4))
      val result = run(dut, SnappyGolden.encodeRaw(records))

      assert(result._3 < 0)
      assert(result._2.contains((41L, 4L)))
      assert(result._1 == Vector(
        ObservedToken(true, literal.take(8), 0, 0, true, false),
        ObservedToken(true, literal.slice(8, 16), 0, 0, false, false),
        ObservedToken(true, literal.drop(16), 0, 0, false, false),
        ObservedToken(false, Vector.empty, 4, 8, false, false),
        ObservedToken(false, Vector.empty, 8, 12, false, false),
        ObservedToken(false, Vector.empty, 8, 4, false, true)))
    }
  }

  it should "decode a long literal length form and an empty raw stream" in {
    test(new SnappyRawTokenParser(107, 64, 8)) { dut =>
      val literal = (0 until 61).map(index => (3 * index) & 0xff).toVector
      val longResult = run(dut, SnappyGolden.encodeRaw(Seq(Literal(literal))))
      assert(longResult._3 < 0)
      assert(longResult._1.flatMap(_.bytes) == literal)
      assert(longResult._1.head.start && longResult._1.last.end)
      assert(longResult._2.contains((61L, 1L)))

      val emptyResult = run(dut, Vector(0))
      assert(emptyResult._1.isEmpty)
      assert(emptyResult._2.contains((0L, 0L)))
      assert(emptyResult._3 < 0)
    }
  }

  it should "reject an invalid offset before exposing a token and recover" in {
    test(new SnappyRawTokenParser(107, 64, 8)) { dut =>
      val invalid = run(dut, Vector(4, 0x0e, 1, 0))
      assert(invalid._1.isEmpty)
      assert(invalid._2.isEmpty)
      assert(invalid._3 == StreamStatus.InvalidOffset.litValue)

      val recovered = run(dut, SnappyGolden.encodeRaw(Seq(
        Literal(Vector(9, 8, 7)))))
      assert(recovered._1.flatMap(_.bytes) == Vector(9, 8, 7))
      assert(recovered._3 < 0)
    }
  }

  it should "reject truncation, length disagreement, and capacity overflow" in {
    test(new SnappyRawTokenParser(107, 16, 8)) { dut =>
      val truncatedVarint = run(dut, Vector(0x80))
      assert(truncatedVarint._3 == StreamStatus.MalformedStream.litValue)

      val truncatedLiteral = run(dut, Vector(2, 0x04, 0xaa))
      assert(truncatedLiteral._1.isEmpty)
      assert(truncatedLiteral._3 == StreamStatus.MalformedStream.litValue)

      val trailing = run(dut, Vector(1, 0x00, 0x41, 0x00))
      assert(trailing._1.isEmpty)
      assert(trailing._3 == StreamStatus.LengthMismatch.litValue)

      val oversized = run(dut, SnappyGolden.encodeRaw(Seq(
        Literal((0 until 17).toVector))))
      assert(oversized._1.isEmpty)
      assert(oversized._3 == StreamStatus.CapacityExceeded.litValue)
    }
  }
  it should "preserve tokens and recover from malformed input with RAM storage" in {
    test(new SnappyRawTokenParser(
      107, 64, 8, useBlockRamStorage = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        val literal = (0 until 17).map(_ + 1).toVector
        val records = Seq(
          Literal(literal),
          Copy(1, 4, 8),
          Copy(2, 8, 12),
          Copy(3, 8, 4))
        val decoded = run(dut, SnappyGolden.encodeRaw(records))
        assert(decoded._3 < 0)
        assert(decoded._2.contains((41L, 4L)))
        assert(decoded._1.flatMap(token =>
          if (token.literal) token.bytes else Vector.empty) == literal)

        val invalid = run(dut, Vector(4, 0x0e, 1, 0))
        assert(invalid._1.isEmpty)
        assert(invalid._2.isEmpty)
        assert(invalid._3 == StreamStatus.InvalidOffset.litValue)

        val recovered = run(dut, SnappyGolden.encodeRaw(Seq(
          Literal(Vector(9, 8, 7)))))
        assert(recovered._1.flatMap(_.bytes) == Vector(9, 8, 7))
        assert(recovered._3 < 0)
      }
  }

  it should "reduce RAM-backed sequential literal parsing cycles with prefetch" in {
    val raw = SnappyGolden.encodeRaw(Seq(
      Literal((0 until 64).map(index => (index * 19) & 0xff).toVector)))
    var baselineCycles = 0
    var prefetchedCycles = 0

    test(new SnappyRawTokenParser(
      107, 64, 8, useBlockRamStorage = true, enableReadPrefetch = false))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        baselineCycles = cyclesToCompletion(dut, raw)
      }
    test(new SnappyRawTokenParser(
      107, 64, 8, useBlockRamStorage = true, enableReadPrefetch = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        prefetchedCycles = cyclesToCompletion(dut, raw)
      }

    assert(prefetchedCycles < baselineCycles,
      s"prefetch=$prefetchedCycles baseline=$baselineCycles")
    info(
      s"Snappy RAM literal64 cycles: baseline=$baselineCycles, prefetched=$prefetchedCycles")
  }

}
