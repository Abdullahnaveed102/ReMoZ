/*
 * ReMoZ | sz3 | Sz3LinearReconstructorSpec
 *
 * - Recover predictable indices and unpredictable raw values under stalls.
 * - Report an impossible predictable reconstruction and recover.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Checks both SZ3 index reconstruction forms, stalls, errors, and recovery. */
class Sz3LinearReconstructorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3LinearReconstructor"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def configure(
      dut: Sz3LinearReconstructor,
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

  it should "recover predictable indices and unpredictable raw values under stalls" in {
    test(new Sz3LinearReconstructor) { dut =>
      final case class Vector(index: Int, predicted: Int, raw: Int, expected: Int)
      val vectors = Seq(
        Vector(32768, 10, 0, 10),
        Vector(32769, 10, 0, 16),
        Vector(32767, 10, 0, 4),
        Vector(0, 1234, Int.MaxValue, Int.MaxValue),
        Vector(0, -9, Int.MinValue, Int.MinValue)
      )
      val random = new Random(0x5332)

      dut.io.out.ready.poke(false.B)
      configure(dut, frameId = 42, errorBound = 3)

      var sendIndex = 0
      var receiveIndex = 0
      var holding = false
      var cycles = 0
      while (receiveIndex < vectors.size && cycles < 500) {
        if (!holding && sendIndex < vectors.size && random.nextBoolean()) {
          holding = true
        }
        if (holding) {
          val current = vectors(sendIndex)
          dut.io.in.bits.quantIndex.poke(current.index.U)
          dut.io.in.bits.predictedValue.poke(bits(current.predicted).U)
          dut.io.in.bits.unpredictableValue.poke(bits(current.raw).U)
          dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((sendIndex == vectors.size - 1).B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire =
          dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          dut.io.out.bits.samples(0).expect(bits(vectors(receiveIndex).expected).U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((receiveIndex == 0).B)
          dut.io.out.bits.frameEnd.expect((receiveIndex == vectors.size - 1).B)
          dut.io.error.valid.expect(false.B)
          receiveIndex += 1
        }

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 500)
      assert(sendIndex == vectors.size)
      assert(receiveIndex == vectors.size)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "report an impossible predictable reconstruction and recover" in {
    test(new Sz3LinearReconstructor) { dut =>
      dut.io.out.ready.poke(true.B)
      configure(dut, frameId = 43, errorBound = 3)

      dut.io.in.bits.quantIndex.poke(32769.U)
      dut.io.in.bits.predictedValue.poke(bits(Int.MaxValue - 4).U)
      dut.io.in.bits.unpredictableValue.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, frameId = 44, errorBound = 7)
      dut.io.in.bits.quantIndex.poke(0.U)
      dut.io.in.bits.predictedValue.poke(0.U)
      dut.io.in.bits.unpredictableValue.poke(bits(Int.MinValue).U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(bits(Int.MinValue).U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
