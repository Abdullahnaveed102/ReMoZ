/*
 * ReMoZ | sz3 | Sz3RecoverySampleJoinerSpec
 *
 * - Join dense indices with only the raw values requested by index zero.
 * - Report marker mismatches without consuming a future raw value.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies sparse-value consumption, metadata validation, and independent stalls. */
class Sz3RecoverySampleJoinerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3RecoverySampleJoiner"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  it should "join dense indices with only the raw values requested by index zero" in {
    test(new Sz3RecoverySampleJoiner) { dut =>
      final case class Vector(index: Int, prediction: Int, raw: Option[Int])
      val vectors = Seq(
        Vector(32768, 10, None),
        Vector(0, -20, Some(Int.MinValue)),
        Vector(32769, 30, None),
        Vector(32767, -40, None),
        Vector(0, 50, Some(Int.MaxValue))
      )
      val rawValues = vectors.flatMap(_.raw)
      val random = new Random(0x5340)

      dut.io.prediction.valid.poke(false.B)
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      var predictionSent = 0
      var indexSent = 0
      var rawSent = 0
      var received = 0
      var predictionHolding = false
      var indexHolding = false
      var rawHolding = false
      var cycles = 0

      while (received < vectors.size && cycles < 3000) {
        if (!predictionHolding && predictionSent < vectors.size &&
            random.nextBoolean()) predictionHolding = true
        if (!indexHolding && indexSent < vectors.size &&
            random.nextBoolean()) indexHolding = true
        if (!rawHolding && rawSent < rawValues.size &&
            random.nextBoolean()) rawHolding = true

        if (predictionHolding) {
          val vector = vectors(predictionSent)
          dut.io.prediction.bits.originalValue.poke(0.U)
          dut.io.prediction.bits.predictedValue.poke(bits(vector.prediction).U)
          dut.io.prediction.bits.frameStart.poke((predictionSent == 0).B)
          dut.io.prediction.bits.frameEnd.poke(
            (predictionSent == vectors.size - 1).B)
          dut.io.prediction.valid.poke(true.B)
        } else {
          dut.io.prediction.valid.poke(false.B)
        }
        if (indexHolding) {
          val vector = vectors(indexSent)
          dut.io.index.bits.quantIndex.poke(vector.index.U)
          dut.io.index.bits.frameStart.poke((indexSent == 0).B)
          dut.io.index.bits.frameEnd.poke((indexSent == vectors.size - 1).B)
          dut.io.index.valid.poke(true.B)
        } else {
          dut.io.index.valid.poke(false.B)
        }
        if (rawHolding) {
          dut.io.unpredictable.bits.value.poke(bits(rawValues(rawSent)).U)
          dut.io.unpredictable.valid.poke(true.B)
        } else {
          dut.io.unpredictable.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val predictionFire =
          dut.io.prediction.valid.peek().litToBoolean &&
            dut.io.prediction.ready.peek().litToBoolean
        val indexFire =
          dut.io.index.valid.peek().litToBoolean &&
            dut.io.index.ready.peek().litToBoolean
        val rawFire =
          dut.io.unpredictable.valid.peek().litToBoolean &&
            dut.io.unpredictable.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean

        assert(predictionFire == indexFire)
        if (dut.io.out.valid.peek().litToBoolean) {
          val expected = vectors(received)
          dut.io.out.bits.quantIndex.expect(expected.index.U)
          dut.io.out.bits.predictedValue.expect(bits(expected.prediction).U)
          dut.io.out.bits.unpredictableValue.expect(
            expected.raw.map(bits).getOrElse(BigInt(0)).U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == vectors.size - 1).B)
          dut.io.error.valid.expect(false.B)
        }

        dut.clock.step()
        if (predictionFire) {
          predictionSent += 1
          predictionHolding = false
        }
        if (indexFire) {
          indexSent += 1
          indexHolding = false
        }
        if (rawFire) {
          rawSent += 1
          rawHolding = false
        }
        if (outFire) received += 1
        cycles += 1
      }

      assert(cycles < 3000)
      assert(predictionSent == vectors.size)
      assert(indexSent == vectors.size)
      assert(rawSent == rawValues.size)
      assert(received == vectors.size)
    }
  }

  it should "report marker mismatches without consuming a future raw value" in {
    test(new Sz3RecoverySampleJoiner) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.prediction.valid.poke(true.B)
      dut.io.index.valid.poke(true.B)

      dut.io.prediction.bits.originalValue.poke(0.U)
      dut.io.prediction.bits.predictedValue.poke(8.U)
      dut.io.prediction.bits.frameStart.poke(true.B)
      dut.io.prediction.bits.frameEnd.poke(true.B)
      dut.io.index.bits.quantIndex.poke(32768.U)
      dut.io.index.bits.frameStart.poke(false.B)
      dut.io.index.bits.frameEnd.poke(true.B)

      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.prediction.ready.expect(true.B)
      dut.io.index.ready.expect(true.B)
      dut.io.unpredictable.ready.expect(false.B)
      dut.clock.step()

      dut.io.prediction.bits.predictedValue.poke(bits(-9).U)
      dut.io.prediction.bits.frameStart.poke(true.B)
      dut.io.prediction.bits.frameEnd.poke(true.B)
      dut.io.index.bits.quantIndex.poke(0.U)
      dut.io.index.bits.frameStart.poke(true.B)
      dut.io.index.bits.frameEnd.poke(true.B)
      dut.io.unpredictable.bits.value.poke(bits(Int.MinValue).U)
      dut.io.unpredictable.valid.poke(true.B)

      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.quantIndex.expect(0.U)
      dut.io.out.bits.predictedValue.expect(bits(-9).U)
      dut.io.out.bits.unpredictableValue.expect(bits(Int.MinValue).U)
      dut.clock.step()
    }
  }
}
