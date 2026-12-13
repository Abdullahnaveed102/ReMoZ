/*
 * ReMoZ | sz3 | Sz3QuantizedSampleSplitterSpec
 *
 * - Split predictable and unpredictable atoms without cross-branch loss.
 * - Consume malformed redundant fields without releasing partial output.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Checks dense/sparse/feedback ordering under independent backpressure. */
class Sz3QuantizedSampleSplitterSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3QuantizedSampleSplitter"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  it should "split predictable and unpredictable atoms without cross-branch loss" in {
    test(new Sz3QuantizedSampleSplitter) { dut =>
      final case class Vector(index: Int, reconstructed: Int, raw: Option[Int])
      val vectors = Seq(
        Vector(32768, 10, None),
        Vector(0, Int.MinValue, Some(Int.MinValue)),
        Vector(32769, 16, None),
        Vector(0, Int.MaxValue, Some(Int.MaxValue)),
        Vector(32767, -4, None)
      )
      val rawValues = vectors.flatMap(_.raw)
      val random = new Random(0x5339)

      dut.io.in.valid.poke(false.B)
      dut.io.index.ready.poke(false.B)
      dut.io.unpredictable.ready.poke(false.B)
      dut.io.feedback.ready.poke(false.B)

      var sent = 0
      var indexReceived = 0
      var rawReceived = 0
      var feedbackReceived = 0
      var inputHolding = false
      var cycles = 0

      while ((indexReceived < vectors.size ||
          rawReceived < rawValues.size ||
          feedbackReceived < vectors.size) && cycles < 2000) {
        if (!inputHolding && sent < vectors.size && random.nextBoolean()) {
          inputHolding = true
        }
        if (inputHolding) {
          val vector = vectors(sent)
          dut.io.in.bits.quantIndex.poke(vector.index.U)
          dut.io.in.bits.reconstructedValue.poke(bits(vector.reconstructed).U)
          dut.io.in.bits.unpredictable.poke(vector.raw.nonEmpty.B)
          dut.io.in.bits.unpredictableValue.poke(
            vector.raw.map(bits).getOrElse(BigInt(0)).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == vectors.size - 1).B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.index.ready.poke(random.nextBoolean().B)
        dut.io.unpredictable.ready.poke(random.nextBoolean().B)
        dut.io.feedback.ready.poke(random.nextBoolean().B)

        val inputFire =
          dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val indexFire =
          dut.io.index.valid.peek().litToBoolean && dut.io.index.ready.peek().litToBoolean
        val rawFire =
          dut.io.unpredictable.valid.peek().litToBoolean &&
            dut.io.unpredictable.ready.peek().litToBoolean
        val feedbackFire =
          dut.io.feedback.valid.peek().litToBoolean &&
            dut.io.feedback.ready.peek().litToBoolean

        if (dut.io.index.valid.peek().litToBoolean) {
          val expected = vectors(indexReceived)
          dut.io.index.bits.quantIndex.expect(expected.index.U)
          dut.io.index.bits.frameStart.expect((indexReceived == 0).B)
          dut.io.index.bits.frameEnd.expect((indexReceived == vectors.size - 1).B)
        }
        if (dut.io.unpredictable.valid.peek().litToBoolean) {
          dut.io.unpredictable.bits.value.expect(bits(rawValues(rawReceived)).U)
        }
        if (dut.io.feedback.valid.peek().litToBoolean) {
          val expected = vectors(feedbackReceived)
          dut.io.feedback.bits.value.expect(bits(expected.reconstructed).U)
          dut.io.feedback.bits.frameStart.expect((feedbackReceived == 0).B)
          dut.io.feedback.bits.frameEnd.expect(
            (feedbackReceived == vectors.size - 1).B)
        }
        dut.io.error.valid.expect(false.B)

        dut.clock.step()
        if (inputFire) {
          sent += 1
          inputHolding = false
        }
        if (indexFire) indexReceived += 1
        if (rawFire) rawReceived += 1
        if (feedbackFire) feedbackReceived += 1
        cycles += 1
      }

      assert(cycles < 2000)
      assert(sent == vectors.size)
      assert(indexReceived == vectors.size)
      assert(rawReceived == rawValues.size)
      assert(feedbackReceived == vectors.size)
    }
  }

  it should "consume malformed redundant fields without releasing partial output" in {
    test(new Sz3QuantizedSampleSplitter) { dut =>
      dut.io.index.ready.poke(true.B)
      dut.io.unpredictable.ready.poke(true.B)
      dut.io.feedback.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)

      dut.io.in.bits.quantIndex.poke(32768.U)
      dut.io.in.bits.reconstructedValue.poke(4.U)
      dut.io.in.bits.unpredictable.poke(true.B)
      dut.io.in.bits.unpredictableValue.poke(4.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.index.valid.expect(false.B)
      dut.io.unpredictable.valid.expect(false.B)
      dut.io.feedback.valid.expect(false.B)
      dut.clock.step()

      // Index zero must return exactly the same value on both raw branches.
      dut.io.in.bits.quantIndex.poke(0.U)
      dut.io.in.bits.reconstructedValue.poke(bits(-7).U)
      dut.io.in.bits.unpredictable.poke(true.B)
      dut.io.in.bits.unpredictableValue.poke(bits(-8).U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.index.valid.expect(false.B)
      dut.io.unpredictable.valid.expect(false.B)
      dut.io.feedback.valid.expect(false.B)
      dut.clock.step()

      dut.io.in.bits.quantIndex.poke(0.U)
      dut.io.in.bits.reconstructedValue.poke(bits(-7).U)
      dut.io.in.bits.unpredictable.poke(true.B)
      dut.io.in.bits.unpredictableValue.poke(bits(-7).U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.index.valid.expect(true.B)
      dut.io.index.bits.quantIndex.expect(0.U)
      dut.io.unpredictable.valid.expect(true.B)
      dut.io.unpredictable.bits.value.expect(bits(-7).U)
      dut.io.feedback.valid.expect(true.B)
      dut.clock.step()
    }
  }
}
