/*
 * ReMoZ | adapters | LsbWordByteAdaptersSpec
 *
 * - Materialize full and partial words as stable eight-byte records.
 * - Reject closed-frame malformed words and accept recovery during each error pulse.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.Decoupled
import chiseltest._
import modularhwcomp.protocol.{LsbBitWord, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only composition of the fixed 64-bit storage-boundary adapters. */
private class LsbWordByteRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new LsbBitWord(64)))
    val out = Decoupled(new LsbBitWord(64))
    val wordError = Output(Bool())
    val byteError = Output(Bool())
  })

  private val serializer = Module(new LsbWordToByteStream)
  private val parser = Module(new ByteStreamToLsbWord)

  serializer.io.in <> io.in
  parser.io.in <> serializer.io.out
  io.out <> parser.io.out
  io.wordError := serializer.io.error.valid
  io.byteError := parser.io.error.valid
}

/** Exact physical-byte materialization, framing, stalls, failures, and reuse. */
class LsbWordToByteStreamSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LsbWordToByteStream"

  it should "materialize full and partial words as stable eight-byte records" in {
    test(new LsbWordToByteStream) { dut =>
      val words = Seq(
        (BigInt("0706050403020100", 16), 64, true, false),
        (BigInt("00000000000a0908", 16), 20, false, true)
      )
      val expected = (0 until 11).toVector ++ Vector.fill(5)(0)
      val observed = ArrayBuffer.empty[(Int, Int, Boolean, Boolean)]
      val random = new Random(0x6b1801)
      var sent = 0
      var sourceHolding = false
      var held: Option[(Int, Int, Boolean, Boolean)] = None
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      while (observed.size < 16 && cycles < 500) {
        held.foreach { expectedHeld =>
          dut.io.out.valid.expect(true.B)
          assert((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.nBytes.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ) == expectedHeld)
        }

        if (!sourceHolding && sent < words.size && random.nextBoolean())
          sourceHolding = true
        if (sent < words.size) {
          val (data, count, start, end) = words(sent)
          dut.io.in.bits.data.poke(data.U)
          dut.io.in.bits.validBits.poke(count.U)
          dut.io.in.bits.frameStart.poke(start.B)
          dut.io.in.bits.frameEnd.poke(end.B)
        }
        dut.io.in.valid.poke(sourceHolding.B)
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        dut.io.error.valid.expect(false.B)

        val inFire = sourceHolding && dut.io.in.ready.peek().litToBoolean
        val outValid = dut.io.out.valid.peek().litToBoolean
        val current = if (outValid) Some((
          dut.io.out.bits.data.peek().litValue.toInt,
          dut.io.out.bits.nBytes.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )) else None
        if (outValid && ready) observed += current.get
        held = if (outValid && !ready) current else None

        dut.clock.step()
        if (inFire) {
          sent += 1
          sourceHolding = false
        }
        cycles += 1
      }

      assert(cycles < 500 && sent == 2)
      assert(observed.map(_._1).toVector == expected)
      assert(observed.forall(_._2 == 1))
      assert(observed.zipWithIndex.forall {
        case ((_, _, start, end), index) =>
          start == (index == 0) && end == (index == 15)
      })
    }
  }

  it should "reject closed-frame malformed words and accept recovery during each error pulse" in {
    test(new LsbWordToByteStream) { dut =>
      val malformed = Seq(
        (BigInt(0), 0, true, true, "zero validBits"),
        (BigInt(0), 65, true, true, "validBits above 64"),
        (BigInt("100", 16), 8, true, true, "nonzero high padding"),
        (BigInt("5a", 16), 8, true, false, "partial nonterminal word"),
        (BigInt("0123456789abcdef", 16), 64, false, true, "missing frameStart")
      )

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      malformed.zipWithIndex.foreach {
        case ((data, count, start, end, clue), caseIndex) =>
          withClue(clue) {
            dut.io.in.bits.data.poke(data.U)
            dut.io.in.bits.validBits.poke(count.U)
            dut.io.in.bits.frameStart.poke(start.B)
            dut.io.in.bits.frameEnd.poke(end.B)
            dut.io.in.valid.poke(true.B)
            dut.io.in.ready.expect(true.B)
            dut.clock.step()

            dut.io.error.valid.expect(true.B)
            dut.io.error.bits.expect(StreamStatus.MalformedStream)
            dut.io.out.valid.expect(false.B)

            // The invalid transfer cleared framing state. A new frame may fire
            // while the registered, one-cycle error indication is visible.
            val recovery = BigInt("0706050403020100", 16) + caseIndex
            dut.io.in.bits.data.poke(recovery.U)
            dut.io.in.bits.validBits.poke(64.U)
            dut.io.in.bits.frameStart.poke(true.B)
            dut.io.in.bits.frameEnd.poke(true.B)
            dut.io.in.ready.expect(true.B)
            dut.clock.step()
            dut.io.in.valid.poke(false.B)
            dut.io.error.valid.expect(false.B)

            val bytes = ArrayBuffer.empty[Int]
            while (bytes.size < 8) {
              dut.io.out.valid.expect(true.B)
              bytes += dut.io.out.bits.data.peek().litValue.toInt
              dut.clock.step()
            }
            assert(bytes.toSeq ==
              (0 until 8).map(index => ((recovery >> (8 * index)) & 0xff).toInt))
          }
      }
    }
  }

  it should "reject a repeated start after a nonterminal word and recover" in {
    test(new LsbWordToByteStream) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke(BigInt("1716151413121110", 16).U)
      dut.io.in.bits.validBits.poke(64.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      for (_ <- 0 until 8) {
        dut.io.out.valid.expect(true.B)
        dut.clock.step()
      }

      dut.io.in.bits.data.poke(BigInt("2726252423222120", 16).U)
      dut.io.in.bits.validBits.poke(64.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)

      dut.io.in.bits.data.poke(BigInt("3736353433323130", 16).U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)

      val recovered = ArrayBuffer.empty[Int]
      for (_ <- 0 until 8) {
        dut.io.out.valid.expect(true.B)
        recovered += dut.io.out.bits.data.peek().litValue.toInt
        dut.clock.step()
      }
      assert(recovered.toSeq == (0x30 until 0x38))
    }
  }
}

/** Complete-word reconstruction, framing, stalls, failures, and reuse. */
class ByteStreamToLsbWordSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ByteStreamToLsbWord"

  it should "reassemble full groups across frames and hold pending words stable" in {
    test(new ByteStreamToLsbWord) { dut =>
      val beats =
        (0 until 16).map(index => (index, index == 0, index == 15)) ++
        (0 until 8).map(index => (0x80 + index, index == 0, index == 7))
      val expected = Seq(
        (BigInt("0706050403020100", 16), true, false),
        (BigInt("0f0e0d0c0b0a0908", 16), false, true),
        (BigInt("8786858483828180", 16), true, true)
      )
      val observed = ArrayBuffer.empty[(BigInt, Int, Boolean, Boolean)]
      val random = new Random(0xb17e64)
      var sent = 0
      var sourceHolding = false
      var held: Option[(BigInt, Int, Boolean, Boolean)] = None
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      while (observed.size < expected.size && cycles < 800) {
        held.foreach { expectedHeld =>
          dut.io.out.valid.expect(true.B)
          assert((
            dut.io.out.bits.data.peek().litValue,
            dut.io.out.bits.validBits.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ) == expectedHeld)
        }

        if (!sourceHolding && sent < beats.size && random.nextInt(3) != 0)
          sourceHolding = true
        val (byte, start, end) = beats.lift(sent).getOrElse((0, false, false))
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.valid.poke(sourceHolding.B)
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        dut.io.error.valid.expect(false.B)

        val inFire = sourceHolding && dut.io.in.ready.peek().litToBoolean
        val outValid = dut.io.out.valid.peek().litToBoolean
        val current = if (outValid) Some((
          dut.io.out.bits.data.peek().litValue,
          dut.io.out.bits.validBits.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )) else None
        if (outValid && ready) observed += current.get
        held = if (outValid && !ready) current else None

        dut.clock.step()
        if (inFire) {
          sent += 1
          sourceHolding = false
        }
        cycles += 1
      }

      assert(cycles < 800 && sent == beats.size)
      assert(observed.map {
        case (data, _, start, end) => (data, start, end)
      }.toSeq == expected)
      assert(observed.forall(_._2 == 64))
    }
  }

  it should "reject closed-frame malformed bytes and accept recovery during each error pulse" in {
    test(new ByteStreamToLsbWord) { dut =>
      val malformed = Seq(
        (0x11, 0, true, false, "zero nBytes"),
        (0x22, 1, false, false, "missing frameStart"),
        (0x33, 1, true, true, "terminal marker before byte seven")
      )

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      malformed.zipWithIndex.foreach {
        case ((byte, count, start, end, clue), caseIndex) =>
          withClue(clue) {
            dut.io.out.ready.poke(false.B)
            dut.io.in.bits.data.poke(byte.U)
            dut.io.in.bits.nBytes.poke(count.U)
            dut.io.in.bits.frameStart.poke(start.B)
            dut.io.in.bits.frameEnd.poke(end.B)
            dut.io.in.valid.poke(true.B)
            dut.io.in.ready.expect(true.B)
            dut.clock.step()

            dut.io.error.valid.expect(true.B)
            dut.io.error.bits.expect(StreamStatus.MalformedStream)
            dut.io.out.valid.expect(false.B)

            // Start a valid frame in the same cycle as the error pulse.
            dut.io.in.bits.data.poke((0x40 + caseIndex).U)
            dut.io.in.bits.nBytes.poke(1.U)
            dut.io.in.bits.frameStart.poke(true.B)
            dut.io.in.bits.frameEnd.poke(false.B)
            dut.io.in.ready.expect(true.B)
            dut.clock.step()
            dut.io.error.valid.expect(false.B)

            for (index <- 1 until 8) {
              dut.io.in.bits.data.poke((0x40 + caseIndex + index).U)
              dut.io.in.bits.frameStart.poke(false.B)
              dut.io.in.bits.frameEnd.poke((index == 7).B)
              dut.io.in.ready.expect(true.B)
              dut.clock.step()
            }
            dut.io.in.valid.poke(false.B)
            dut.io.out.valid.expect(true.B)
            dut.io.out.bits.validBits.expect(64.U)
            dut.io.out.bits.frameStart.expect(true.B)
            dut.io.out.bits.frameEnd.expect(true.B)
            dut.io.out.ready.poke(true.B)
            dut.clock.step()
            dut.io.out.valid.expect(false.B)
          }
      }
    }
  }

  it should "reject repeated starts and mid-group termination before clean reuse" in {
    test(new ByteStreamToLsbWord) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke(0x10.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.clock.step()
      dut.io.in.bits.data.poke(0x11.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)

      // This malformed short frame starts during the preceding error pulse.
      for (index <- 0 until 4) {
        dut.io.in.bits.data.poke((0x20 + index).U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 3).B)
        dut.clock.step()
        if (index < 3) dut.io.error.valid.expect(false.B)
      }
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)

      // Recover again with one exact storage word.
      for (index <- 0 until 8) {
        dut.io.in.bits.data.poke((0x30 + index).U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 7).B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(BigInt("3736353433323130", 16).U)
      dut.io.out.bits.validBits.expect(64.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
    }
  }

  it should "keep a nonterminal frame open across idle cycles until another full group arrives" in {
    test(new ByteStreamToLsbWord) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      for (index <- 0 until 8) {
        dut.io.in.bits.data.poke(index.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step()

      for (_ <- 0 until 24) {
        dut.io.error.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.in.valid.poke(true.B)
      for (index <- 0 until 8) {
        dut.io.in.bits.data.poke((8 + index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke(false.B)
        dut.io.in.bits.frameEnd.poke((index == 7).B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(BigInt("0f0e0d0c0b0a0908", 16).U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}

/** The pair is a physical-storage inverse, not an LsbBitWord record inverse. */
class LsbWordByteRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the LSB word/byte adapter pair"

  it should "preserve partial terminal data while normalizing validBits to 64" in {
    test(new LsbWordByteRoundTripHarness) { dut =>
      val partialData = BigInt("00000000000abcde", 16)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke(partialData.U)
      dut.io.in.bits.validBits.poke(20.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 40) {
        dut.io.wordError.expect(false.B)
        dut.io.byteError.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 40)
      dut.io.out.bits.data.expect(partialData.U)
      dut.io.out.bits.validBits.expect(64.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)

      for (_ <- 0 until 4) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(partialData.U)
        dut.io.out.bits.validBits.expect(64.U)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.wordError.expect(false.B)
      dut.io.byteError.expect(false.B)
    }
  }
}
