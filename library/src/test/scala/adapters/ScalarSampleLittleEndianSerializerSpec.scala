/*
 * ReMoZ | adapters | ScalarSampleLittleEndianSerializerSpec
 *
 * - Serialize 8/16/32/64-bit scalar frames under stalls.
 * - Reject malformed markers before bytes and recover.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Checks little-endian bytes, frame markers, stalls, and error recovery. */
class ScalarSampleLittleEndianSerializerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ScalarSampleLittleEndianSerializer"

  private def checkWidth(
      sampleBits: Int,
      values: Seq[BigInt]
  ): Unit = {
    test(new ScalarSampleLittleEndianSerializer(sampleBits)) { dut =>
      val sampleBytes = sampleBits / 8
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      var inputIndex = 0
      var cycle = 0
      while (observed.size < values.size * sampleBytes && cycle < 300) {
        val offer = inputIndex < values.size
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.samples(0).poke(values(inputIndex).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((inputIndex == values.size - 1).B)
        }
        val ready = cycle % 4 != 1
        dut.io.out.ready.poke(ready.B)

        val inputFire =
          dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (inputFire) inputIndex += 1
        cycle += 1
      }

      assert(cycle < 300)
      val expectedBytes = values.flatMap { value =>
        (0 until sampleBytes).map(index =>
          ((value >> (8 * index)) & 0xff).toInt)
      }
      assert(observed.map(_._1).toSeq == expectedBytes)
      assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == observed.size - 1)
      })
    }
  }

  it should "serialize 8/16/32/64-bit scalar frames under stalls" in {
    checkWidth(8, Seq(BigInt(0x12), BigInt(0xff)))
    checkWidth(16, Seq(BigInt(0x1234), BigInt(0xabcd)))
    checkWidth(32, Seq(BigInt("12345678", 16), BigInt("fedcba98", 16)))
    checkWidth(64, Seq(
      BigInt("0123456789abcdef", 16),
      BigInt("fedcba9876543210", 16)))
  }

  it should "reject malformed markers before bytes and recover" in {
    test(new ScalarSampleLittleEndianSerializer(16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke("h1234".U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect("h34".U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect("h12".U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject invalid lane counts and accept recovery during the error pulse" in {
    test(new ScalarSampleLittleEndianSerializer(16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke("hbeef".U)
      dut.io.in.bits.nSamples.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      // The error is a next-cycle pulse. A fresh frame can be accepted during
      // that pulse because malformed input returns the serializer to idle.
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.in.bits.samples(0).poke("hcafe".U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect("hfe".U)
      dut.io.out.bits.nBytes.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect("hca".U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject a repeated frame start after a complete nonterminal sample" in {
    test(new ScalarSampleLittleEndianSerializer(16)) { dut =>
      dut.io.out.ready.poke(true.B)

      def acceptSample(value: Int, start: Boolean, end: Boolean): Unit = {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.samples(0).poke(value.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      acceptSample(0x1234, start = true, end = false)
      dut.io.out.valid.expect(true.B)
      dut.clock.step(2)
      dut.io.out.valid.expect(false.B)

      // The frame remains open even though the complete first sample drained.
      acceptSample(0xabcd, start = true, end = true)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "hold every reserved output byte stable under backpressure" in {
    test(new ScalarSampleLittleEndianSerializer(32)) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke("h89abcdef".U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val expected = Seq(0xef, 0xcd, 0xab, 0x89)
      for ((byte, index) <- expected.zipWithIndex) {
        for (_ <- 0 until 3) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.data.expect(byte.U)
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == expected.size - 1).B)
          dut.io.in.ready.expect(false.B)
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "preserve an open frame across idle cycles and handle back-to-back frames" in {
    test(new ScalarSampleLittleEndianSerializer(16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)

      def sendAndDrain(
          value: Int,
          start: Boolean,
          end: Boolean,
          expected: Seq[(Int, Boolean, Boolean)]
      ): Unit = {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.samples(0).poke(value.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        for ((byte, byteStart, byteEnd) <- expected) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.data.expect(byte.U)
          dut.io.out.bits.frameStart.expect(byteStart.B)
          dut.io.out.bits.frameEnd.expect(byteEnd.B)
          dut.clock.step()
        }
        dut.io.out.valid.expect(false.B)
      }

      sendAndDrain(
        0x1122,
        start = true,
        end = false,
        Seq((0x22, true, false), (0x11, false, false))
      )

      // No command or timeout exists: an open but idle frame is legal.
      for (_ <- 0 until 5) {
        dut.io.in.ready.expect(true.B)
        dut.io.out.valid.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      sendAndDrain(
        0x3344,
        start = false,
        end = true,
        Seq((0x44, false, false), (0x33, false, true))
      )
      sendAndDrain(
        0x5566,
        start = true,
        end = true,
        Seq((0x66, true, false), (0x55, false, true))
      )
    }
  }

  it should "discard a reserved sample on reset and accept a fresh frame" in {
    test(new ScalarSampleLittleEndianSerializer(16)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke("h3412".U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect("h12".U)

      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke("h7856".U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect("h56".U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect("h78".U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
