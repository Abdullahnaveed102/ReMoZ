/*
 * ReMoZ | adapters | ScalarSampleLittleEndianParserSpec
 *
 * - Parse 8/16/32/64-bit little-endian scalar frames under stalls.
 * - Reject partial-sample termination and recover cleanly.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Checks exact scalar reconstruction, stalls, malformed input, and reuse. */
class ScalarSampleLittleEndianParserSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ScalarSampleLittleEndianParser"

  private def checkWidth(sampleBits: Int, values: Seq[BigInt]): Unit = {
    test(new ScalarSampleLittleEndianParser(sampleBits)) { dut =>
      val sampleBytes = sampleBits / 8
      val bytes = values.flatMap { value =>
        (0 until sampleBytes).map(index =>
          ((value >> (8 * index)) & 0xff).toInt)
      }
      val observed = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      var send = 0
      var cycle = 0
      while (observed.size < values.size && cycle < 400) {
        dut.io.in.valid.poke((send < bytes.size).B)
        dut.io.in.bits.data.poke(bytes.lift(send).getOrElse(0).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((send == 0).B)
        dut.io.in.bits.frameEnd.poke((send == bytes.size - 1).B)
        val outReady = cycle % 4 != 1
        dut.io.out.ready.poke(outReady.B)

        val inputFire = send < bytes.size &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && outReady) {
          dut.io.out.bits.nSamples.expect(1.U)
          observed += ((
            dut.io.out.bits.samples(0).peek().litValue,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (inputFire) send += 1
        cycle += 1
      }

      assert(cycle < 400)
      assert(send == bytes.size)
      assert(observed.map(_._1).toSeq == values)
      assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == values.size - 1)
      })
    }
  }

  it should "parse 8/16/32/64-bit little-endian scalar frames under stalls" in {
    checkWidth(8, Seq(BigInt(0x12), BigInt(0xff)))
    checkWidth(16, Seq(BigInt(0x1234), BigInt(0xabcd)))
    checkWidth(32, Seq(BigInt("12345678", 16), BigInt("fedcba98", 16)))
    checkWidth(64, Seq(
      BigInt("0123456789abcdef", 16),
      BigInt("fedcba9876543210", 16)))
  }

  it should "reject partial-sample termination and recover cleanly" in {
    test(new ScalarSampleLittleEndianParser(16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke("h34".U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      val bytes = Seq(0xcd, 0xab)
      var send = 0
      while (send < bytes.size) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(bytes(send).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((send == 0).B)
        dut.io.in.bits.frameEnd.poke((send == 1).B)
        if (dut.io.in.ready.peek().litToBoolean) send += 1
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect("habcd".U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "hold a completed sample stable while its consumer stalls" in {
    test(new ScalarSampleLittleEndianParser(16)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.bits.data.poke("h78".U)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.bits.data.poke("h56".U)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      for (_ <- 0 until 4) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.samples(0).expect("h5678".U)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(true.B)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject invalid byte counts and accept recovery during the error pulse" in {
    test(new ScalarSampleLittleEndianParser(16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke("hff".U)
      dut.io.in.bits.nBytes.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      // Recovery traffic is legal in the same cycle as the unbackpressured
      // next-cycle error pulse.
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.in.bits.data.poke("h78".U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.clock.step()

      dut.io.error.valid.expect(false.B)
      dut.io.in.bits.data.poke("h56".U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect("h5678".U)
      dut.io.out.bits.nSamples.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject missing and repeated frame starts" in {
    test(new ScalarSampleLittleEndianParser(16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)

      def offer(byte: Int, start: Boolean, end: Boolean): Unit = {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      offer(0x12, start = false, end = false)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)

      offer(0x34, start = true, end = false)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(false.B)
      offer(0x12, start = true, end = true)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "reject frame termination at every preterminal byte of a 32-bit sample" in {
    test(new ScalarSampleLittleEndianParser(32)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)

      for (earlyEndIndex <- 0 until 3) {
        for (index <- 0 to earlyEndIndex) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.data.poke((0x40 + index).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == earlyEndIndex).B)
          dut.io.in.ready.expect(true.B)
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }
    }
  }

  it should "retain a partial sample through idle and parse complete back-to-back frames" in {
    test(new ScalarSampleLittleEndianParser(32)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)

      def sendByte(byte: Int, start: Boolean, end: Boolean): Unit = {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      def expectSample(
          value: BigInt,
          start: Boolean,
          end: Boolean
      ): Unit = {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.samples(0).expect(value.U)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect(start.B)
        dut.io.out.bits.frameEnd.expect(end.B)
        dut.clock.step()
        dut.io.out.valid.expect(false.B)
      }

      sendByte(0x44, start = true, end = false)
      sendByte(0x33, start = false, end = false)

      // There is no length command or timeout. A silent partial sample remains
      // reserved and can be completed later without an error.
      for (_ <- 0 until 5) {
        dut.io.in.ready.expect(true.B)
        dut.io.out.valid.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      sendByte(0x22, start = false, end = false)
      sendByte(0x11, start = false, end = false)
      expectSample(BigInt("11223344", 16), start = true, end = false)

      Seq(0x88, 0x77, 0x66, 0x55).zipWithIndex.foreach {
        case (byte, index) =>
          sendByte(
            byte,
            start = false,
            end = index == 3
          )
      }
      expectSample(BigInt("55667788", 16), start = false, end = true)

      Seq(0xdd, 0xcc, 0xbb, 0xaa).zipWithIndex.foreach {
        case (byte, index) =>
          sendByte(
            byte,
            start = index == 0,
            end = index == 3
          )
      }
      expectSample(BigInt("aabbccdd", 16), start = true, end = true)
    }
  }

  it should "discard a partial sample on reset and accept a fresh frame" in {
    test(new ScalarSampleLittleEndianParser(16)) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke("h12".U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)

      Seq(0x56, 0x78).zipWithIndex.foreach { case (byte, index) =>
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 1).B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect("h7856".U)
      dut.io.out.bits.nSamples.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
