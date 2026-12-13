/*
 * ReMoZ | coding | LsbBitReservoirByteFedSpec
 *
 * - Reject illegal counts without input and recover.
 * - Round-trip widths 1 through 64 across bytes under stalls.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Directly connects the selected 64-bit field writer to the byte-fed reader. */
class LsbBitReservoirByteFedRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val field = Flipped(Decoupled(new LsbBitField(64)))
    val request = Flipped(Decoupled(new LsbBitReadRequest(64)))
    val out = Decoupled(new LsbBitReadResponse(64))
    val error = Valid(StreamStatus())
    val word = Valid(new LsbBitWord(8))
  })

  private val writer = Module(new LsbBitReservoirWriter(64, 8))
  private val reader = Module(new LsbBitReservoirReader(64, 8))

  writer.io.in <> io.field
  reader.io.in <> writer.io.out
  reader.io.request <> io.request
  io.out <> reader.io.out
  io.error := reader.io.error

  io.word.valid := writer.io.out.valid && writer.io.out.ready
  io.word.bits := writer.io.out.bits
}

/** Locks the generic 64-bit logical-field/eight-bit physical-word service. */
class LsbBitReservoirByteFedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LsbBitReservoirReader(64, 8)"

  private case class Field(data: BigInt, count: Int)
  private case class Word(
      data: BigInt,
      validBits: Int,
      frameStart: Boolean,
      frameEnd: Boolean
  )

  it should "reject illegal counts without input and recover" in {
    test(new LsbBitReservoirReader(maxReadBits = 64, wordBits = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.in.bits.data.poke(0.U)
      dut.io.in.bits.validBits.poke(0.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.request.valid.poke(false.B)
      dut.io.request.bits.bitCount.poke(0.U)
      dut.io.request.bits.finishFrame.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def rejectWithoutInput(count: Int, finish: Boolean): Unit = {
        dut.io.request.bits.bitCount.poke(count.U)
        dut.io.request.bits.finishFrame.poke(finish.B)
        dut.io.request.valid.poke(true.B)
        dut.io.request.ready.expect(true.B)
        dut.clock.step()
        dut.io.request.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      // Both values fit the seven-bit request field but exceed maxReadBits.
      // Neither malformed request may wait for a source byte or terminal marker.
      rejectWithoutInput(count = 65, finish = false)
      rejectWithoutInput(count = 127, finish = false)
      rejectWithoutInput(count = 0, finish = false)
      rejectWithoutInput(count = 65, finish = true)

      // The abort path clears all state and immediately admits a fresh frame.
      dut.io.in.bits.data.poke(0x5a.U)
      dut.io.in.bits.validBits.poke(8.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.request.bits.bitCount.poke(8.U)
      dut.io.request.bits.finishFrame.poke(false.B)
      dut.io.request.valid.poke(true.B)
      dut.io.request.ready.expect(true.B)
      dut.clock.step()
      dut.io.request.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0x5a.U)
      dut.io.out.bits.bitCount.expect(8.U)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step()

      dut.io.request.bits.bitCount.poke(0.U)
      dut.io.request.bits.finishFrame.poke(true.B)
      dut.io.request.valid.poke(true.B)
      dut.io.request.ready.expect(true.B)
      dut.clock.step()
      dut.io.request.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0.U)
      dut.io.out.bits.bitCount.expect(0.U)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "round-trip widths 1 through 64 across bytes under stalls" in {
    test(new LsbBitReservoirByteFedRoundTripHarness) { dut =>
      val widths = (1 to 64).toVector :+ 5
      val fields = widths.zipWithIndex.map { case (width, index) =>
        val mask = (BigInt(1) << width) - 1
        val mixed = BigInt("9e3779b97f4a7c15", 16) * (index + 1) ^
          (BigInt(index + 3) << ((index * 7) % 59))
        Field(mixed & mask, width)
      }
      val (streamData, totalBits) = fields.foldLeft((BigInt(0), 0)) {
        case ((data, offset), field) =>
          (data | (field.data << offset), offset + field.count)
      }
      val expectedWords = Vector.tabulate((totalBits + 7) / 8) { index =>
        val remaining = totalBits - index * 8
        Word(
          data = (streamData >> (index * 8)) & 0xff,
          validBits = math.min(8, remaining),
          frameStart = index == 0,
          frameEnd = index == (totalBits + 7) / 8 - 1
        )
      }
      val requests = fields.map(field =>
        (field.count, false, field.data, false)) :+
        ((0, true, BigInt(0), true))
      val observedWords = ArrayBuffer.empty[Word]
      val observedResponses =
        ArrayBuffer.empty[(BigInt, Int, Boolean)]
      val random = new Random(0x6408)
      var fieldIndex = 0
      var requestIndex = 0
      var holdField = false
      var holdRequest = false
      var heldResponse = Option.empty[(BigInt, Int, Boolean)]
      var cycles = 0

      dut.io.field.valid.poke(false.B)
      dut.io.field.bits.data.poke(0.U)
      dut.io.field.bits.bitCount.poke(0.U)
      dut.io.field.bits.frameStart.poke(false.B)
      dut.io.field.bits.frameEnd.poke(false.B)
      dut.io.request.valid.poke(false.B)
      dut.io.request.bits.bitCount.poke(0.U)
      dut.io.request.bits.finishFrame.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observedResponses.size < requests.size && cycles < 30000) {
        if (!holdField && fieldIndex < fields.size &&
            random.nextInt(4) != 0) holdField = true
        dut.io.field.valid.poke(holdField.B)
        if (holdField) {
          val field = fields(fieldIndex)
          dut.io.field.bits.data.poke(field.data.U)
          dut.io.field.bits.bitCount.poke(field.count.U)
          dut.io.field.bits.frameStart.poke((fieldIndex == 0).B)
          dut.io.field.bits.frameEnd.poke((fieldIndex == fields.size - 1).B)
        }

        if (!holdRequest && requestIndex < requests.size &&
            random.nextInt(3) != 0) holdRequest = true
        dut.io.request.valid.poke(holdRequest.B)
        if (holdRequest) {
          val (count, finish, _, _) = requests(requestIndex)
          dut.io.request.bits.bitCount.poke(count.U)
          dut.io.request.bits.finishFrame.poke(finish.B)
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
          observedWords += Word(
            dut.io.word.bits.data.peek().litValue,
            dut.io.word.bits.validBits.peek().litValue.toInt,
            dut.io.word.bits.frameStart.peek().litToBoolean,
            dut.io.word.bits.frameEnd.peek().litToBoolean
          )
        }

        dut.clock.step()
        if (fieldFire) {
          fieldIndex += 1
          holdField = false
        }
        if (requestFire) {
          requestIndex += 1
          holdRequest = false
        }
        cycles += 1
      }

      assert(cycles < 30000)
      assert(fieldIndex == fields.size)
      assert(requestIndex == requests.size)
      assert(observedWords.toVector == expectedWords)
      assert(expectedWords.last.validBits == 5)
      assert(observedResponses.toVector == requests.map {
        case (count, _, data, end) => (data, count, end)
      })
    }
  }

  it should "reject malformed byte streams and validate terminal padding" in {
    test(new LsbBitReservoirReader(maxReadBits = 64, wordBits = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.request.valid.poke(false.B)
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
        while (!dut.io.in.ready.peek().litToBoolean && cycles < 40) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 40)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      def sendRequest(count: Int, finish: Boolean): Unit = {
        dut.io.request.bits.bitCount.poke(count.U)
        dut.io.request.bits.finishFrame.poke(finish.B)
        dut.io.request.valid.poke(true.B)
        var cycles = 0
        while (!dut.io.request.ready.peek().litToBoolean && cycles < 40) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 40)
        dut.clock.step()
        dut.io.request.valid.poke(false.B)
      }

      def awaitError(): Unit = {
        var cycles = 0
        while (!dut.io.error.valid.peek().litToBoolean && cycles < 40) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 40)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      def awaitResponse(data: BigInt, count: Int, end: Boolean): Unit = {
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 40) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 40)
        dut.io.out.bits.data.expect(data.U)
        dut.io.out.bits.bitCount.expect(count.U)
        dut.io.out.bits.frameEnd.expect(end.B)
        dut.clock.step()
      }

      // Zero is reserved for finish; a zero-width format section bypasses this
      // reader instead of issuing a normal reservoir request.
      sendRequest(count = 0, finish = false)
      awaitError()
      sendWord(0, validBits = 0, start = true, end = true)
      awaitError()
      sendWord(0, validBits = 9, start = true, end = true)
      awaitError()
      sendWord(0xe0, validBits = 5, start = true, end = true)
      awaitError()
      sendWord(0x1b, validBits = 5, start = true, end = false)
      awaitError()
      sendWord(0x5a, validBits = 8, start = false, end = true)
      awaitError()

      // A terminal marker discloses truncation immediately to a pending read.
      sendWord(0x5a, validBits = 8, start = true, end = false)
      sendWord(0x0b, validBits = 4, start = false, end = true)
      sendRequest(count = 13, finish = false)
      awaitError()

      // Finish is structurally backpressured until the terminal byte arrives.
      sendWord(0x5a, validBits = 8, start = true, end = false)
      dut.io.request.bits.bitCount.poke(0.U)
      dut.io.request.bits.finishFrame.poke(true.B)
      dut.io.request.valid.poke(true.B)
      for (_ <- 0 until 3) {
        dut.io.request.ready.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.request.valid.poke(false.B)
      sendWord(0x1b, validBits = 5, start = false, end = true)

      // No byte after a terminal marker can be consumed before finish.
      dut.io.in.bits.data.poke(1.U)
      dut.io.in.bits.validBits.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      for (_ <- 0 until 3) {
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)

      // The 13-bit response crosses the physical-byte boundary and remains
      // stable throughout downstream backpressure.
      dut.io.out.ready.poke(false.B)
      sendRequest(count = 13, finish = false)
      for (_ <- 0 until 4) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(BigInt("1b5a", 16).U)
        dut.io.out.bits.bitCount.expect(13.U)
        dut.io.out.bits.frameEnd.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      sendRequest(count = 0, finish = true)
      awaitResponse(0, count = 0, end = true)

      // A storage-expanded terminal byte may retain fewer than eight zero
      // padding bits after the authoritative logical field is consumed.
      sendWord(0x5a, validBits = 8, start = true, end = false)
      sendWord(0x1b, validBits = 8, start = false, end = true)
      sendRequest(count = 13, finish = false)
      awaitResponse(BigInt("1b5a", 16), count = 13, end = false)
      sendRequest(count = 0, finish = true)
      awaitResponse(0, count = 0, end = true)
      dut.io.error.valid.expect(false.B)
    }
  }
}
