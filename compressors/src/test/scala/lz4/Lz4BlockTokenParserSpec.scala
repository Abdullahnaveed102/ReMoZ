/*
 * ReMoZ | lz4 | Lz4BlockTokenParserSpec
 *
 * - Split extended literals and preserve match and frame markers.
 * - Complete a canonical empty block without inventing a token.
 */

package modularhwcomp.formats.lz4

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.Lz4Golden
import modularhwcomp.testutil.Lz4Golden.Sequence
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies direct validated LZ4 block conversion into shared-LZ tokens. */
class Lz4BlockTokenParserSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4BlockTokenParser"

  private case class ObservedToken(
      literal: Boolean,
      bytes: Vector[Int],
      offset: Int,
      length: Int,
      start: Boolean,
      end: Boolean)

  private def projectRoot: Path =
    Paths.get(System.getProperty("user.dir")).toAbsolutePath.normalize.getParent

  private def run(
      dut: Lz4BlockTokenParser,
      payload: Seq[Int]
  ): (Vector[ObservedToken], BigInt, Boolean) = {
    require(payload.nonEmpty)
    val random = new Random(0x4c340700L + payload.size)
    val observed = ArrayBuffer.empty[ObservedToken]
    var sent = 0
    var status = BigInt(-1)
    var completed = false
    var cycles = 0

    while (!completed && status < 0 && cycles < 5000) {
      if (sent < payload.size) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(payload(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == payload.size - 1).B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.ready.poke((cycles % 4 != 1).B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val literal =
          dut.io.out.bits.kind.peek().litValue == LzTokenKind.Literal.litValue
        val length = dut.io.out.bits.literalLength.peek().litValue.toInt
        val data = dut.io.out.bits.literalData.peek().litValue
        observed += ObservedToken(
          literal,
          (0 until length).map(index =>
            ((data >> (8 * index)) & 0xff).toInt).toVector,
          dut.io.out.bits.offset.peek().litValue.toInt,
          dut.io.out.bits.matchLength.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean)
      }
      if (dut.io.done.peek().litToBoolean) {
        completed = true
      }
      if (dut.io.error.valid.peek().litToBoolean) {
        status = dut.io.error.bits.peek().litValue
      }

      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }

    assert(sent == payload.size && cycles < 5000)
    (observed.toVector, status, completed)
  }

  private def cyclesToCompletion(
      dut: Lz4BlockTokenParser,
      payload: Seq[Int]
  ): Int = {
    var sent = 0
    var cycles = 0
    var completed = false
    dut.io.out.ready.poke(true.B)
    while (!completed && cycles < 5000) {
      if (sent < payload.size) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(payload(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == payload.size - 1).B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      val accepted = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      assert(!dut.io.error.valid.peek().litToBoolean)
      completed = dut.io.done.peek().litToBoolean
      dut.clock.step()
      if (accepted) sent += 1
      cycles += 1
    }
    assert(completed && sent == payload.size && cycles < 5000)
    cycles
  }

  it should "split extended literals and preserve match and frame markers" in {
    test(new Lz4BlockTokenParser(96, 64, 8)) { dut =>
      val first = (0 until 15).map(index => index + 1).toVector
      val last = Vector(9, 8, 7)
      val payload = Lz4Golden.encodeBlock(Seq(
        Sequence(first, offset = 5, matchLength = 19),
        Sequence(last)))
      val result = run(dut, payload)

      assert(result._2 < 0 && result._3)
      assert(result._1 == Vector(
        ObservedToken(true, first.take(8), 0, 0, true, false),
        ObservedToken(true, first.drop(8), 0, 0, false, false),
        ObservedToken(false, Vector.empty, 5, 19, false, false),
        ObservedToken(true, last, 0, 0, false, true)))
    }
  }

  it should "complete a canonical empty block without inventing a token" in {
    test(new Lz4BlockTokenParser(96, 64, 8)) { dut =>
      val result = run(dut, Vector(0))
      assert(result._1.isEmpty)
      assert(result._2 < 0)
      assert(result._3)
    }
  }

  it should "reject an invalid offset before exposing its preceding literal" in {
    test(new Lz4BlockTokenParser(96, 64, 8)) { dut =>
      val result = run(dut, Vector(0x10, 0xaa, 0x00, 0x00))
      assert(result._1.isEmpty)
      assert(result._2 == StreamStatus.InvalidOffset.litValue)
      assert(!result._3)

      val recovered = run(dut, Lz4Golden.encodeBlock(Seq(
        Sequence(Vector(1, 2, 3)))))
      assert(recovered._1.map(_.bytes).flatten == Vector(1, 2, 3))
      assert(recovered._2 < 0 && recovered._3)
    }
  }

  it should "reject truncated extensions and decoded-capacity overflow" in {
    test(new Lz4BlockTokenParser(96, 16, 8)) { dut =>
      val truncated = run(dut, Vector(0xf0))
      assert(truncated._2 == StreamStatus.MalformedStream.litValue)

      val oversized = run(dut, Lz4Golden.encodeBlock(Seq(
        Sequence((0 until 17).toVector))))
      assert(oversized._1.isEmpty)
      assert(oversized._2 == StreamStatus.CapacityExceeded.litValue)

      val matchOversized = run(dut, Lz4Golden.encodeBlock(Seq(
        Sequence(Vector(0x5a), offset = 1, matchLength = 19))))
      assert(matchOversized._1.isEmpty)
      assert(
        matchOversized._2 == StreamStatus.CapacityExceeded.litValue)
      assert(!matchOversized._3)
    }
  }
  it should "preserve tokens and recover from malformed input with RAM storage" in {
    test(new Lz4BlockTokenParser(
      96, 64, 8, useBlockRamStorage = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        val first = (0 until 15).map(index => index + 1).toVector
        val last = Vector(9, 8, 7)
        val payload = Lz4Golden.encodeBlock(Seq(
          Sequence(first, offset = 5, matchLength = 19),
          Sequence(last)))
        val decoded = run(dut, payload)
        assert(decoded._2 < 0 && decoded._3)
        assert(decoded._1 == Vector(
          ObservedToken(true, first.take(8), 0, 0, true, false),
          ObservedToken(true, first.drop(8), 0, 0, false, false),
          ObservedToken(false, Vector.empty, 5, 19, false, false),
          ObservedToken(true, last, 0, 0, false, true)))

        val invalid = run(dut, Vector(0x10, 0xaa, 0x00, 0x00))
        assert(invalid._1.isEmpty)
        assert(invalid._2 == StreamStatus.InvalidOffset.litValue)
        assert(!invalid._3)

        val recovered = run(dut, Lz4Golden.encodeBlock(Seq(
          Sequence(Vector(1, 2, 3)))))
        assert(recovered._1.flatMap(_.bytes) == Vector(1, 2, 3))
        assert(recovered._2 < 0 && recovered._3)
      }
  }

  it should "parse and replay the pinned AMD raw block exactly" in {
    val fixture = projectRoot.resolve(
      "compressors/00_original/AMD_Vitis_Libraries_v2022.1_update3/" +
        "data_compression/L1/tests/lz4_decompress")
    val original = Files.readAllBytes(fixture.resolve("sample.txt")).map(_ & 0xff)
    val encoded = Files.readAllBytes(fixture.resolve("sample.txt.encoded"))
      .drop(4).map(_ & 0xff)

    test(new Lz4BlockTokenParser(
      4144, 4096, 8, useBlockRamStorage = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.clock.setTimeout(0)
        val result = run(dut, encoded)
        assert(result._2 < 0 && result._3)
        assert(result._1.nonEmpty)
        assert(result._1.head.start)
        assert(result._1.last.end,
          s"last token missing frame end: ${result._1.takeRight(12)}")
        assert(result._1.drop(1).forall(!_.start))
        assert(result._1.dropRight(1).forall(!_.end))

        val replayed = ArrayBuffer.empty[Int]
        result._1.foreach { token =>
          if (token.literal) replayed ++= token.bytes
          else {
            for (_ <- 0 until token.length) {
              assert(token.offset > 0 && token.offset <= replayed.size)
              replayed += replayed(replayed.size - token.offset)
            }
          }
        }
        assert(replayed.toArray.sameElements(original),
          s"decoded=${replayed.size} expected=${original.length} final=${result._1.takeRight(12)}")
      }
  }

  it should "reduce RAM-backed sequential literal parsing cycles with prefetch" in {
    val payload = Lz4Golden.encodeBlock(Seq(
      Sequence((0 until 64).map(index => (index * 13) & 0xff).toVector)))
    var baselineCycles = 0
    var prefetchedCycles = 0

    test(new Lz4BlockTokenParser(
      96, 64, 8, useBlockRamStorage = true, enableReadPrefetch = false))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        baselineCycles = cyclesToCompletion(dut, payload)
      }
    test(new Lz4BlockTokenParser(
      96, 64, 8, useBlockRamStorage = true, enableReadPrefetch = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        prefetchedCycles = cyclesToCompletion(dut, payload)
      }

    assert(prefetchedCycles < baselineCycles,
      s"prefetch=$prefetchedCycles baseline=$baselineCycles")
    info(
      s"LZ4 RAM literal64 cycles: baseline=$baselineCycles, prefetched=$prefetchedCycles")
  }
}
