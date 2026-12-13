/*
 * ReMoZ | sz3 | Sz3Binary32RecoverySampleJoinerSpec
 *
 * - Join predictions and indices while consuming only requested raw words.
 * - Consume and diagnose marker and prediction-validity failures.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class Sz3Binary32RecoverySampleJoinerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3Binary32RecoverySampleJoiner"

  it should "join predictions and indices while consuming only requested raw words" in {
    test(new Sz3Binary32RecoverySampleJoiner) { dut =>
      final case class Entry(index: Int, prediction: Long, raw: Option[Long])
      val entries = Vector(
        Entry(32768, 0x3f800000L, None),
        Entry(0, 0x40000000L, Some(0x7fc12345L)),
        Entry(32769, 0xbf800000L, None),
        Entry(0, 0L, Some(0x80000000L))
      )
      val rawWords = entries.flatMap(_.raw)
      val random = new Random(0x533346504a4f494eL)
      dut.io.prediction.valid.poke(false.B)
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      var p = 0
      var i = 0
      var r = 0
      var received = 0
      var cycles = 0
      while (received < entries.size && cycles < 2000) {
        val offerP = p < entries.size && random.nextBoolean()
        val offerI = i < entries.size && random.nextBoolean()
        val offerR = r < rawWords.size && random.nextBoolean()
        if (offerP) {
          val entry = entries(p)
          dut.io.prediction.bits.originalBits.poke(0.U)
          dut.io.prediction.bits.predictedBits.poke(entry.prediction.U)
          dut.io.prediction.bits.arithmeticExceptionFlags.poke((p & 3).U)
          dut.io.prediction.bits.isValid.poke(true.B)
          dut.io.prediction.bits.status.poke(StreamStatus.Success)
          dut.io.prediction.bits.frameStart.poke((p == 0).B)
          dut.io.prediction.bits.frameEnd.poke((p == entries.size - 1).B)
        }
        dut.io.prediction.valid.poke(offerP.B)
        if (offerI) {
          val entry = entries(i)
          dut.io.index.bits.quantIndex.poke(entry.index.U)
          dut.io.index.bits.frameStart.poke((i == 0).B)
          dut.io.index.bits.frameEnd.poke((i == entries.size - 1).B)
        }
        dut.io.index.valid.poke(offerI.B)
        if (offerR) dut.io.unpredictable.bits.value.poke(rawWords(r).U)
        dut.io.unpredictable.valid.poke(offerR.B)
        dut.io.out.ready.poke(random.nextBoolean().B)

        val pFire = dut.io.prediction.valid.peek().litToBoolean &&
          dut.io.prediction.ready.peek().litToBoolean
        val iFire = dut.io.index.valid.peek().litToBoolean &&
          dut.io.index.ready.peek().litToBoolean
        val rFire = dut.io.unpredictable.valid.peek().litToBoolean &&
          dut.io.unpredictable.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        assert(pFire == iFire)
        if (dut.io.out.valid.peek().litToBoolean) {
          val expected = entries(received)
          dut.io.out.bits.quantIndex.expect(expected.index.U)
          dut.io.out.bits.predictedBits.expect(expected.prediction.U)
          dut.io.out.bits.unpredictableBits.expect(
            expected.raw.getOrElse(0L).U)
          dut.io.out.bits.arithmeticExceptionFlags.expect((received & 3).U)
          dut.io.out.bits.isValid.expect(true.B)
          dut.io.out.bits.status.expect(StreamStatus.Success)
          dut.io.error.valid.expect(false.B)
        }
        dut.clock.step()
        if (pFire) p += 1
        if (iFire) i += 1
        if (rFire) r += 1
        if (outFire) received += 1
        cycles += 1
      }
      assert(cycles < 2000)
      assert(p == entries.size && i == entries.size)
      assert(r == rawWords.size && received == entries.size)
    }
  }

  it should "consume and diagnose marker and prediction-validity failures" in {
    test(new Sz3Binary32RecoverySampleJoiner) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.prediction.valid.poke(true.B)
      dut.io.index.valid.poke(true.B)
      dut.io.prediction.bits.originalBits.poke(0.U)
      dut.io.prediction.bits.predictedBits.poke(0x3f800000L.U)
      dut.io.prediction.bits.arithmeticExceptionFlags.poke(0.U)
      dut.io.prediction.bits.isValid.poke(true.B)
      dut.io.prediction.bits.status.poke(StreamStatus.Success)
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
      dut.clock.step()

      dut.io.prediction.bits.isValid.poke(false.B)
      dut.io.prediction.bits.status.poke(StreamStatus.Success)
      dut.io.prediction.bits.frameStart.poke(true.B)
      dut.io.index.bits.frameStart.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()

      dut.io.prediction.bits.status.poke(StreamStatus.ArithmeticOverflow)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
    }
  }
}
