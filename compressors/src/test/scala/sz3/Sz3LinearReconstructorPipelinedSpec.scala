/*
 * ReMoZ | sz3 | Sz3LinearReconstructorPipelinedSpec
 *
 * - Reconstruct predictable and raw samples exactly under stalls.
 * - Sustain the documented two-cycle initiation interval.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies exact baseline arithmetic with two registered arithmetic stages. */
class Sz3LinearReconstructorPipelinedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3LinearReconstructorPipelined"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def configure(
      dut: Sz3LinearReconstructorPipelined,
      frameId: Int,
      errorBound: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.absErrorBound.poke(errorBound.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.in.valid.poke(false.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  it should "reconstruct predictable and raw samples exactly under stalls" in {
    test(new Sz3LinearReconstructorPipelined) { dut =>
      final case class Vector(index: Int, predicted: Int, raw: Int, expected: Int)
      val vectors = Seq(
        Vector(32768, 10, 0, 10),
        Vector(32769, 10, 0, 16),
        Vector(32767, 10, 0, 4),
        Vector(0, 1234, Int.MaxValue, Int.MaxValue),
        Vector(0, -9, Int.MinValue, Int.MinValue)
      )
      val random = new Random(0x5350)

      dut.io.out.ready.poke(false.B)
      configure(dut, frameId = 52, errorBound = 3)

      var sent = 0
      var received = 0
      var holding = false
      var cycles = 0
      while (received < vectors.size && cycles < 800) {
        if (!holding && sent < vectors.size && random.nextBoolean()) {
          holding = true
        }
        if (holding) {
          val current = vectors(sent)
          dut.io.in.bits.quantIndex.poke(current.index.U)
          dut.io.in.bits.predictedValue.poke(bits(current.predicted).U)
          dut.io.in.bits.unpredictableValue.poke(bits(current.raw).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == vectors.size - 1).B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire =
          dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          dut.io.out.bits.samples(0).expect(bits(vectors(received).expected).U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == vectors.size - 1).B)
          dut.io.error.valid.expect(false.B)
          received += 1
        }

        dut.clock.step()
        if (inFire) {
          sent += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 800)
      assert(sent == vectors.size)
      assert(received == vectors.size)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "sustain the documented two-cycle initiation interval" in {
    test(new Sz3LinearReconstructorPipelined) { dut =>
      val predictions = Seq(10, 20, 30, 40, 50)
      val expected = predictions.map(_ + 6)
      val acceptedAt = ArrayBuffer.empty[Int]
      val observed = ArrayBuffer.empty[BigInt]

      dut.io.out.ready.poke(true.B)
      configure(dut, frameId = 53, errorBound = 3)

      var sent = 0
      var cycle = 0
      while (observed.size < expected.size && cycle < 40) {
        if (sent < predictions.size) {
          dut.io.in.bits.quantIndex.poke(32769.U)
          dut.io.in.bits.predictedValue.poke(bits(predictions(sent)).U)
          dut.io.in.bits.unpredictableValue.poke(0.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == predictions.size - 1).B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        val inFire =
          dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        if (inFire) {
          acceptedAt += cycle
          sent += 1
        }
        if (outFire) {
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycle += 1
      }

      assert(sent == predictions.size)
      assert(observed == expected.map(bits))
      assert(acceptedAt.sliding(2).forall(window =>
        window.length < 2 || window(1) - window(0) == 2))
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "hold a pending output stable under backpressure" in {
    test(new Sz3LinearReconstructorPipelined) { dut =>
      dut.io.out.ready.poke(false.B)
      configure(dut, frameId = 54, errorBound = 7)

      dut.io.in.bits.quantIndex.poke(32769.U)
      dut.io.in.bits.predictedValue.poke(bits(-20).U)
      dut.io.in.bits.unpredictableValue.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      for (_ <- 0 until 5) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.samples(0).expect(bits(-6).U)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(true.B)
        dut.io.in.ready.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "report overflow before accepting another sample and recover" in {
    test(new Sz3LinearReconstructorPipelined) { dut =>
      dut.io.out.ready.poke(true.B)
      configure(dut, frameId = 55, errorBound = 3)

      dut.io.in.bits.quantIndex.poke(32769.U)
      dut.io.in.bits.predictedValue.poke(bits(Int.MaxValue - 4).U)
      dut.io.in.bits.unpredictableValue.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      dut.io.in.bits.quantIndex.poke(0.U)
      dut.io.in.bits.predictedValue.poke(0.U)
      dut.io.in.bits.unpredictableValue.poke(bits(123).U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()

      dut.io.in.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, frameId = 56, errorBound = 7)
      dut.io.in.bits.quantIndex.poke(0.U)
      dut.io.in.bits.predictedValue.poke(0.U)
      dut.io.in.bits.unpredictableValue.poke(bits(Int.MinValue).U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(bits(Int.MinValue).U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
