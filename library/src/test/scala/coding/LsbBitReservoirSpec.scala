/*
 * ReMoZ | coding | LsbBitReservoirSpec
 *
 * - Pack repeated frames without padding between their fields.
 * - Round-trip stateful maximum expansion and repeated frames under stalls.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ZfpStreamGolden
import modularhwcomp.testutil.ZfpStreamGolden.Field
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Connects the generic writer and request-driven reader at their physical-word
  * boundary. The word port is a passive handshake monitor used to lock the
  * exact writer expansion without weakening backpressure between the two cores.
  */
class LsbBitReservoirRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val field = Flipped(Decoupled(new LsbBitField(136)))
    val request = Flipped(Decoupled(new LsbBitReadRequest(64)))
    val out = Decoupled(new LsbBitReadResponse(64))
    val error = Valid(StreamStatus())
    val word = Valid(new LsbBitWord(64))
  })

  private val writer = Module(new LsbBitReservoirWriter(136, 64))
  private val reader = Module(new LsbBitReservoirReader(64, 64))

  writer.io.in <> io.field
  reader.io.in <> writer.io.out
  reader.io.request <> io.request
  io.out <> reader.io.out
  io.error := reader.io.error

  io.word.valid := writer.io.out.valid && writer.io.out.ready
  io.word.bits := writer.io.out.bits
}

/** Locks field/word ordering, cross-boundary reads, stalls, and finish checks. */
class LsbBitReservoirWriterSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LsbBitReservoirWriter"

  it should "pack repeated frames without padding between their fields" in {
    test(new LsbBitReservoirWriter(136, 64)) { dut =>
      val fields = Seq(
        Field(BigInt("15", 16), 5, frameStart = true, frameEnd = false),
        Field(BigInt("2aaaaaaaaaaaaaaaaa", 16), 70, false, false),
        Field(BigInt("0f123456789abcde", 16), 60, false, true),
        Field((BigInt(1) << 136) - 3, 136, true, true),
        Field(BigInt("fedcba9876543210", 16), 64, true, true)
      )
      val expected = ZfpStreamGolden.packFields(fields)
      val observed = ArrayBuffer.empty[ZfpStreamGolden.Word]
      val random = new Random(0x1b17)
      var inputIndex = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < expected.size && cycles < 1000) {
        if (!holding && inputIndex < fields.size && random.nextBoolean())
          holding = true
        if (holding) {
          val field = fields(inputIndex)
          dut.io.in.bits.data.poke(field.data.U)
          dut.io.in.bits.bitCount.poke(field.bitCount.U)
          dut.io.in.bits.frameStart.poke(field.frameStart.B)
          dut.io.in.bits.frameEnd.poke(field.frameEnd.B)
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

      assert(cycles < 1000)
      assert(inputIndex == fields.size)
      assert(observed.toSeq == expected)
    }
  }
}

class LsbBitReservoirRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LsbBitReservoirWriter connected to LsbBitReservoirReader"

  it should "round-trip stateful maximum expansion and repeated frames under stalls" in {
    test(new LsbBitReservoirRoundTripHarness) { dut =>
      val mask63 = (BigInt(1) << 63) - 1
      val mask136 = (BigInt(1) << 136) - 1
      val prefix63 = (
        (BigInt(1) << 62) | BigInt("123456789abcdef", 16)
      ) & mask63
      val payload136 = (
        (BigInt(1) << 135) |
          (BigInt(1) << 129) |
          BigInt("123456789abcdef0011223344556677", 16)
      ) & mask136
      val exact64 = BigInt("fedcba9876543210", 16)
      val oneBit = BigInt(1)

      // The first 63-bit field leaves the maximum legal resident remainder.
      // Appending the final 136-bit field makes a 199-bit frame: three complete
      // words plus a seven-bit terminal word.
      val fields = Seq(
        Field(prefix63, 63, frameStart = true, frameEnd = false),
        Field(payload136, 136, frameStart = false, frameEnd = true),
        Field(exact64, 64, frameStart = true, frameEnd = true),
        Field(oneBit, 1, frameStart = true, frameEnd = true)
      )
      val frame199 = prefix63 | (payload136 << 63)
      val requestPlan = Seq(
        (64, false, frame199 & ((BigInt(1) << 64) - 1), false),
        (64, false, (frame199 >> 64) & ((BigInt(1) << 64) - 1), false),
        (64, false, (frame199 >> 128) & ((BigInt(1) << 64) - 1), false),
        (7, false, (frame199 >> 192) & 0x7f, false),
        (0, true, BigInt(0), true),
        (64, false, exact64, false),
        (0, true, BigInt(0), true),
        (1, false, oneBit, false),
        (0, true, BigInt(0), true)
      )
      val expectedWords = ZfpStreamGolden.packFields(fields)
      assert(expectedWords.map(_.validBits) == Seq(64, 64, 64, 7, 64, 1))

      val observedWords = ArrayBuffer.empty[ZfpStreamGolden.Word]
      val observedResponses = ArrayBuffer.empty[(BigInt, Int, Boolean)]
      val random = new Random(0x6c17)
      var fieldIndex = 0
      var requestIndex = 0
      var holdingField = false
      var holdingRequest = false
      var heldResponse: Option[(BigInt, Int, Boolean)] = None
      var cycles = 0

      dut.io.field.valid.poke(false.B)
      dut.io.field.bits.data.poke(0.U)
      dut.io.field.bits.bitCount.poke(1.U)
      dut.io.field.bits.frameStart.poke(false.B)
      dut.io.field.bits.frameEnd.poke(false.B)
      dut.io.request.valid.poke(false.B)
      dut.io.request.bits.bitCount.poke(1.U)
      dut.io.request.bits.finishFrame.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while ((fieldIndex < fields.size ||
          requestIndex < requestPlan.size ||
          observedResponses.size < requestPlan.size ||
          observedWords.size < expectedWords.size) && cycles < 5000) {
        if (!holdingField && fieldIndex < fields.size &&
            random.nextInt(3) != 0) {
          holdingField = true
        }
        if (holdingField) {
          val field = fields(fieldIndex)
          dut.io.field.bits.data.poke(field.data.U)
          dut.io.field.bits.bitCount.poke(field.bitCount.U)
          dut.io.field.bits.frameStart.poke(field.frameStart.B)
          dut.io.field.bits.frameEnd.poke(field.frameEnd.B)
          dut.io.field.valid.poke(true.B)
        } else {
          dut.io.field.valid.poke(false.B)
        }

        if (!holdingRequest && requestIndex < requestPlan.size &&
            random.nextInt(3) != 0) {
          holdingRequest = true
        }
        if (holdingRequest) {
          val (count, finish, _, _) = requestPlan(requestIndex)
          dut.io.request.bits.bitCount.poke(count.U)
          dut.io.request.bits.finishFrame.poke(finish.B)
          dut.io.request.valid.poke(true.B)
        } else {
          dut.io.request.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)
        dut.io.error.valid.expect(false.B)

        val fieldFire = dut.io.field.valid.peek().litToBoolean &&
          dut.io.field.ready.peek().litToBoolean
        val requestFire = dut.io.request.valid.peek().litToBoolean &&
          dut.io.request.ready.peek().litToBoolean
        val responseValid = dut.io.out.valid.peek().litToBoolean
        val responseReady = dut.io.out.ready.peek().litToBoolean
        val response = (
          dut.io.out.bits.data.peek().litValue,
          dut.io.out.bits.bitCount.peek().litValue.toInt,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )

        heldResponse.foreach { held =>
          assert(responseValid)
          assert(response == held)
        }
        if (responseValid && !responseReady) heldResponse = Some(response)
        if (responseValid && responseReady) {
          observedResponses += response
          heldResponse = None
        }

        if (dut.io.word.valid.peek().litToBoolean) {
          observedWords += ZfpStreamGolden.Word(
            dut.io.word.bits.data.peek().litValue,
            dut.io.word.bits.validBits.peek().litValue.toInt,
            dut.io.word.bits.frameStart.peek().litToBoolean,
            dut.io.word.bits.frameEnd.peek().litToBoolean
          )
        }

        dut.clock.step()
        if (fieldFire) {
          fieldIndex += 1
          holdingField = false
        }
        if (requestFire) {
          requestIndex += 1
          holdingRequest = false
        }
        cycles += 1
      }

      assert(cycles < 5000)
      assert(fieldIndex == fields.size)
      assert(requestIndex == requestPlan.size)
      assert(observedWords.toSeq == expectedWords)
      assert(observedWords.take(4).map(_.validBits).toSeq == Seq(64, 64, 64, 7))
      assert(observedWords.take(4).head.frameStart)
      assert(observedWords.take(4).last.frameEnd)
      assert(observedWords.take(4).slice(1, 3).forall(word =>
        !word.frameStart && !word.frameEnd))
      assert(observedResponses.toSeq == requestPlan.map {
        case (count, _, data, end) => (data, count, end)
      })
    }
  }
}

class LsbBitReservoirReaderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LsbBitReservoirReader"

  it should "serve cross-word requests and validate zero terminal padding" in {
    test(new LsbBitReservoirReader(64, 64)) { dut =>
      val streamData = (BigInt(1) << 129) |
        BigInt("123456789abcdef0123456789abcdef", 16)
      val words = ZfpStreamGolden.packFields(Seq(
        Field(streamData, 130, frameStart = true, frameEnd = true)
      ))
      val requestCounts = Seq(5, 64, 1, 60, 0)
      val expectedData = Seq(0, 5, 69, 70).zip(requestCounts.take(4)).map {
        case (offset, count) =>
          (streamData >> offset) & ((BigInt(1) << count) - 1)
      }
      val observed = ArrayBuffer.empty[(BigInt, Int, Boolean)]
      val random = new Random(0x2b17)
      var wordIndex = 0
      var requestIndex = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.request.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < requestCounts.size && cycles < 1000) {
        if (wordIndex < words.size && random.nextBoolean()) {
          val word = words(wordIndex)
          dut.io.in.bits.data.poke(word.data.U)
          dut.io.in.bits.validBits.poke(word.validBits.U)
          dut.io.in.bits.frameStart.poke(word.frameStart.B)
          dut.io.in.bits.frameEnd.poke(word.frameEnd.B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        if (requestIndex < requestCounts.size && random.nextBoolean()) {
          val count = requestCounts(requestIndex)
          dut.io.request.bits.bitCount.poke(count.U)
          dut.io.request.bits.finishFrame.poke((count == 0).B)
          dut.io.request.valid.poke(true.B)
        } else {
          dut.io.request.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)
        dut.io.error.valid.expect(false.B)

        val wordFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val requestFire = dut.io.request.valid.peek().litToBoolean &&
          dut.io.request.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.data.peek().litValue,
            dut.io.out.bits.bitCount.peek().litValue.toInt,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }

        dut.clock.step()
        if (wordFire) wordIndex += 1
        if (requestFire) requestIndex += 1
        cycles += 1
      }

      assert(cycles < 1000)
      assert(wordIndex == words.size)
      assert(requestIndex == requestCounts.size)
      assert(observed.take(4).map(_._1).toSeq == expectedData)
      assert(observed.take(4).forall { case (_, count, end) =>
        count > 0 && !end
      })
      assert(observed.last == ((BigInt(0), 0, true)))
    }
  }

  it should "reject malformed words, truncation, nonzero padding, and extra words" in {
    test(new LsbBitReservoirReader(64, 64)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.request.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)

      def awaitError(limit: Int = 20): Unit = {
        var cycles = 0
        while (!dut.io.error.valid.peek().litToBoolean && cycles < limit) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < limit)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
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

      def request(count: Int, finish: Boolean): Unit = {
        dut.io.request.bits.bitCount.poke(count.U)
        dut.io.request.bits.finishFrame.poke(finish.B)
        dut.io.request.valid.poke(true.B)
        while (!dut.io.request.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.request.valid.poke(false.B)
      }

      // An exactly full final word is consumed and finished without padding.
      val exactWord = BigInt("fedcba9876543210", 16)
      sendWord(exactWord, validBits = 64, start = true, end = true)
      request(64, finish = false)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.data.expect(exactWord.U)
      dut.io.out.bits.bitCount.expect(64.U)
      dut.clock.step()
      request(0, finish = true)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()

      // A partial word may only terminate a frame.
      sendWord(0, validBits = 7, start = true, end = false)
      awaitError()

      // A five-bit request cannot be served by a four-bit final word.
      sendWord(0xa, validBits = 4, start = true, end = true)
      request(5, finish = false)
      awaitError()

      // Consume one logical bit, then expose a nonzero terminal padding bit.
      sendWord(0x80, validBits = 8, start = true, end = true)
      request(1, finish = false)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      request(0, finish = true)
      awaitError()

      // A complete unused word is never a legal final flush.
      sendWord(0, validBits = 64, start = true, end = true)
      request(0, finish = true)
      awaitError()
    }
  }
  it should "enforce structural arbitration and recover through storage padding" in {
    test(new LsbBitReservoirReader(maxReadBits = 5, wordBits = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.in.bits.data.poke(0.U)
      dut.io.in.bits.validBits.poke(8.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.request.valid.poke(false.B)
      dut.io.request.bits.bitCount.poke(1.U)
      dut.io.request.bits.finishFrame.poke(false.B)
      dut.io.out.ready.poke(true.B)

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
        var cycles = 0
        while (!dut.io.in.ready.peek().litToBoolean && cycles < 30) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 30)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      def sendRequest(count: Int, finish: Boolean): Unit = {
        dut.io.request.bits.bitCount.poke(count.U)
        dut.io.request.bits.finishFrame.poke(finish.B)
        dut.io.request.valid.poke(true.B)
        var cycles = 0
        while (!dut.io.request.ready.peek().litToBoolean && cycles < 30) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 30)
        dut.clock.step()
        dut.io.request.valid.poke(false.B)
      }

      def awaitError(): Unit = {
        var cycles = 0
        while (!dut.io.error.valid.peek().litToBoolean && cycles < 30) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 30)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      def awaitResponse(
          data: BigInt,
          count: Int,
          frameEnd: Boolean
      ): Unit = {
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 30) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 30)
        dut.io.out.bits.data.expect(data.U)
        dut.io.out.bits.bitCount.expect(count.U)
        dut.io.out.bits.frameEnd.expect(frameEnd.B)
        dut.clock.step()
      }

      // Illegal physical counts, high padding, and frame markers each abort the
      // current frame. The next first word can start recovery immediately.
      sendWord(0, validBits = 0, start = true, end = true)
      awaitError()
      sendWord(0, validBits = 9, start = true, end = true)
      awaitError()
      sendWord(0x80, validBits = 7, start = true, end = true)
      awaitError()
      sendWord(0x12, validBits = 8, start = false, end = true)
      awaitError()
      sendWord(0x34, validBits = 8, start = true, end = false)
      sendWord(0x56, validBits = 8, start = true, end = true)
      awaitError()

      // Count zero is not a normal request. Count six is physically encodable
      // but exceeds this reader's configured five-bit request maximum.
      sendRequest(0, finish = false)
      awaitError()
      sendWord(0x2a, validBits = 6, start = true, end = true)
      sendRequest(6, finish = false)
      awaitError()
      sendWord(1, validBits = 1, start = true, end = true)
      sendRequest(1, finish = true)
      awaitError()

      // A finish request remains backpressured until a terminal word arrives.
      sendWord(0xac, validBits = 8, start = true, end = false)
      dut.io.request.bits.bitCount.poke(0.U)
      dut.io.request.bits.finishFrame.poke(true.B)
      dut.io.request.valid.poke(true.B)
      for (_ <- 0 until 3) {
        dut.io.request.ready.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.request.valid.poke(false.B)
      sendWord(1, validBits = 1, start = false, end = true)
      sendRequest(5, finish = false)
      awaitResponse(0x0c, count = 5, frameEnd = false)
      sendRequest(4, finish = false)
      awaitResponse(0x0d, count = 4, frameEnd = false)
      sendRequest(0, finish = true)
      awaitResponse(0, count = 0, frameEnd = true)

      // Once a terminal word has arrived, a following frame is backpressured
      // rather than consumed or reported as a second malformed beat.
      sendWord(0x15, validBits = 5, start = true, end = true)
      dut.io.in.bits.data.poke(1.U)
      dut.io.in.bits.validBits.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      for (_ <- 0 until 3) {
        dut.io.in.ready.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      sendRequest(5, finish = false)
      awaitResponse(0x15, count = 5, frameEnd = false)
      sendRequest(0, finish = true)
      awaitResponse(0, count = 0, frameEnd = true)

      // A storage boundary may materialize a five-bit logical payload as one
      // full byte. After consuming five bits, three zero padding bits remain;
      // finish accepts them because fewer than one complete word is buffered.
      sendWord(0x15, validBits = 8, start = true, end = true)
      sendRequest(5, finish = false)
      awaitResponse(0x15, count = 5, frameEnd = false)
      sendRequest(0, finish = true)
      awaitResponse(0, count = 0, frameEnd = true)
      dut.io.error.valid.expect(false.B)
    }
  }

}
