/*
 * ReMoZ | zfp | ZfpEmbeddedStreamSpec
 *
 * - Match contiguous 64-bit words from C-derived records.
 * - Recover C-derived records and count-derived block tags under stalls.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.{ZfpEmbeddedGolden, ZfpStreamGolden}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

private object ZfpEmbeddedStreamVectors {
  val cRecords: Seq[ZfpEmbeddedGolden.Record] = Seq(
    ZfpEmbeddedGolden.Record(0, 0, 1),
    ZfpEmbeddedGolden.Record(0, 3, 3),
    ZfpEmbeddedGolden.Record(0, 1, 4),
    ZfpEmbeddedGolden.Record(3, BigInt("8633", 16), 16),
    ZfpEmbeddedGolden.Record(
      31,
      BigInt("34d4d4d4d4d4d4d4d4d4d4d4d4d4d4daf", 16),
      130
    )
  )

  val cWords: Seq[ZfpStreamGolden.Word] = Seq(
    ZfpStreamGolden.Word(
      BigInt("9b5ff86331881800", 16), 64, frameStart = true, frameEnd = false),
    ZfpStreamGolden.Word(
      BigInt("9a9a9a9a9a9a9a9a", 16), 64, frameStart = false, frameEnd = false),
    ZfpStreamGolden.Word(
      BigInt("69a9a9a9a9a9a", 16), 51, frameStart = false, frameEnd = true)
  )
}

/** Exact multi-record word packing derived from the local C payload records. */
class ZfpEmbeddedStreamWriterSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpEmbeddedStreamWriter"

  it should "match contiguous 64-bit words from C-derived records" in {
    test(new ZfpEmbeddedStreamWriter) { dut =>
      import ZfpEmbeddedStreamVectors._

      assert(ZfpStreamGolden.packRecords(cRecords) == cWords)
      val observed = ArrayBuffer.empty[ZfpStreamGolden.Word]
      val random = new Random(0x3b17)
      var inputIndex = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < cWords.size && cycles < 2000) {
        if (!holding && inputIndex < cRecords.size && random.nextBoolean())
          holding = true
        if (holding) {
          val record = cRecords(inputIndex)
          dut.io.in.bits.tag.frameId.poke(92.U)
          dut.io.in.bits.tag.blockIndex.poke(inputIndex.U)
          dut.io.in.bits.tag.itemCount.poke(
            (if (inputIndex == cRecords.size - 1) 3 else 4).U)
          dut.io.in.bits.tag.lastBlock.poke(
            (inputIndex == cRecords.size - 1).B)
          dut.io.in.bits.precisionCode.poke(record.precisionCode.U)
          dut.io.in.bits.payload.poke(record.payload.U)
          dut.io.in.bits.payloadBitCount.poke(record.payloadBitCount.U)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ZfpStreamGolden.Word(
            dut.io.out.bits.data.peek().litValue,
            dut.io.out.bits.validBits.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          )
        }

        dut.clock.step()
        if (inFire) {
          inputIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 2000)
      assert(inputIndex == cRecords.size)
      assert(observed.toSeq == cWords)
    }
  }
}

/** Count-driven parsing, tag reconstruction, terminal validation, and recovery. */
class ZfpEmbeddedStreamReaderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpEmbeddedStreamReader"

  private def configure(
      dut: ZfpEmbeddedStreamReader,
      sourceItems: BigInt,
      frameId: Int = 93
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sourceItemCount.poke(sourceItems.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  it should "recover C-derived records and count-derived block tags under stalls" in {
    test(new ZfpEmbeddedStreamReader) { dut =>
      import ZfpEmbeddedStreamVectors._

      val observed = ArrayBuffer.empty[
        (Int, Int, Boolean, Int, BigInt, Int)]
      val random = new Random(0x4b17)
      var wordIndex = 0
      var holdingWord = false
      var cycles = 0

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      configure(dut, sourceItems = 19)

      while (observed.size < cRecords.size && cycles < 5000) {
        if (!holdingWord && wordIndex < cWords.size && random.nextBoolean())
          holdingWord = true
        if (holdingWord) {
          val word = cWords(wordIndex)
          dut.io.in.bits.data.poke(word.data.U)
          dut.io.in.bits.validBits.poke(word.validBits.U)
          dut.io.in.bits.frameStart.poke(word.frameStart.B)
          dut.io.in.bits.frameEnd.poke(word.frameEnd.B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)
        dut.io.error.valid.expect(false.B)

        val wordFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
            dut.io.out.bits.tag.itemCount.peek().litValue.toInt,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
            dut.io.out.bits.precisionCode.peek().litValue.toInt,
            dut.io.out.bits.payload.peek().litValue,
            dut.io.out.bits.payloadBitCount.peek().litValue.toInt
          ))
        }

        dut.clock.step()
        if (wordFire) {
          wordIndex += 1
          holdingWord = false
        }
        cycles += 1
      }

      assert(cycles < 5000)
      assert(wordIndex == cWords.size)
      assert(observed.size == cRecords.size)
      observed.zip(cRecords).zipWithIndex.foreach {
        case (((blockIndex, itemCount, lastBlock, precision, payload, count),
            expected), index) =>
          assert(blockIndex == index)
          assert(itemCount == (if (index == cRecords.size - 1) 3 else 4))
          assert(lastBlock == (index == cRecords.size - 1))
          assert(precision == expected.precisionCode)
          assert(payload == expected.payload)
          assert(count == expected.payloadBitCount)
      }
    }
  }

  it should "reject invalid configuration and malformed terminal streams" in {
    test(new ZfpEmbeddedStreamReader) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def awaitError(expected: StreamStatus.Type, limit: Int = 500): Unit = {
        var cycles = 0
        while (!dut.io.error.valid.peek().litToBoolean && cycles < limit) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < limit)
        dut.io.error.bits.expect(expected)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      def sendWord(
          data: BigInt,
          validBits: Int,
          start: Boolean,
          end: Boolean
      ): Unit = {
        dut.io.in.bits.data.poke(data.U)
        dut.io.in.bits.validBits.poke(validBits.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      configure(dut, sourceItems = 0)
      awaitError(StreamStatus.UnsupportedConfig)

      // Precision consumes five bits; the zero-block payload needs a sixth.
      configure(dut, sourceItems = 1)
      sendWord(0, validBits = 5, start = true, end = true)
      awaitError(StreamStatus.MalformedStream)

      // A nonzero bit after the six-bit zero record is not terminal padding.
      configure(dut, sourceItems = 1)
      sendWord(BigInt(1) << 6, validBits = 7, start = true, end = true)
      awaitError(StreamStatus.MalformedStream)

      configure(dut, sourceItems = 1)
      sendWord(0, validBits = 6, start = false, end = true)
      awaitError(StreamStatus.MalformedStream)

      configure(dut, sourceItems = 1)
      sendWord(0, validBits = 6, start = true, end = false)
      awaitError(StreamStatus.MalformedStream)
    }
  }
}
