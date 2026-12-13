/*
 * ReMoZ | shared / zstd | AmdZstdPhysicalStreamAdaptersSpec
 *
 * - Encode scalar input bytes and append exactly one terminal word.
 * - Reject malformed encoder framing without forwarding the beat.
 */

package modularhwcomp.formats.zstd

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

class AmdZstdPhysicalStreamAdaptersSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "AMD Zstandard physical stream adapters"

  private def pokeEncoderByte(
      dut: AmdZstdEncoderInputAdapter,
      value: Int,
      start: Boolean,
      end: Boolean,
      nBytes: Int = 1
  ): Unit = {
    dut.io.in.bits.data.poke(value.U)
    dut.io.in.bits.nBytes.poke(nBytes.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
  }

  private def pokeDecoderByte(
      dut: AmdZstdDecoderInputAdapter,
      value: Int,
      start: Boolean,
      end: Boolean,
      nBytes: Int = 1
  ): Unit = {
    dut.io.in.bits.data.poke(value.U)
    dut.io.in.bits.nBytes.poke(nBytes.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
  }

  it should "encode scalar input bytes and append exactly one terminal word" in {
    test(new AmdZstdEncoderInputAdapter) { dut =>
      dut.io.abort.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      pokeEncoderByte(dut, 0x12, start = true, end = false)
      dut.io.in.valid.poke(true.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.expect(0x112.U)
      dut.io.in.ready.expect(false.B)
      dut.clock.step(2)
      dut.io.out.bits.expect(0x112.U)

      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      pokeEncoderByte(dut, 0x34, start = false, end = true)
      dut.io.out.bits.expect(0x134.U)
      dut.clock.step()

      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.expect(0.U)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "reject malformed encoder framing without forwarding the beat" in {
    test(new AmdZstdEncoderInputAdapter) { dut =>
      dut.io.abort.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.in.valid.poke(true.B)
      pokeEncoderByte(dut, 0x55, start = false, end = true)

      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "pack decoder input as little-endian words plus a terminal pair" in {
    test(new AmdZstdDecoderInputAdapter) { dut =>
      dut.io.abort.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)

      val first = Seq(0x11, 0x22, 0x33, 0x44)
      first.zipWithIndex.foreach { case (value, index) =>
        pokeDecoderByte(
          dut,
          value,
          start = index == 0,
          end = false
        )
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect("h44332211".U)
      dut.io.out.bits.nBytes.expect(4.U)
      dut.clock.step()

      pokeDecoderByte(dut, 0x55, start = false, end = true)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0x55.U)
      dut.io.out.bits.nBytes.expect(1.U)
      dut.clock.step()

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0.U)
      dut.io.out.bits.nBytes.expect(0.U)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "clear a partial decoder word after a malformed marker" in {
    test(new AmdZstdDecoderInputAdapter) { dut =>
      dut.io.abort.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)

      pokeDecoderByte(dut, 0xaa, start = true, end = false)
      dut.clock.step()
      pokeDecoderByte(dut, 0xbb, start = true, end = true)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)

      dut.clock.step()
      dut.io.in.valid.poke(true.B)
      pokeDecoderByte(dut, 0xcc, start = true, end = true)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0xcc.U)
      dut.io.out.bits.nBytes.expect(1.U)
    }
  }

  private def encoderRecord(data: BigInt, count: Int): BigInt =
    (BigInt(count) << 32) | data

  private def decoderRecord(data: BigInt, mask: Int): BigInt =
    (data << 8) | BigInt(mask)

  private def sendEncoderRecord(
      dut: AmdZstdEncoderOutputAdapter,
      value: BigInt
  ): Unit = {
    dut.io.in.bits.poke(value.U)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def sendDecoderRecord(
      dut: AmdZstdDecoderOutputAdapter,
      value: BigInt
  ): Unit = {
    dut.io.in.bits.poke(value.U)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "serialize encoder words with exact whole-frame markers and stalls" in {
    test(new AmdZstdEncoderOutputAdapter) { dut =>
      dut.io.abort.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      sendEncoderRecord(dut, encoderRecord(0x44332211L, 4))
      dut.io.out.valid.expect(false.B)
      sendEncoderRecord(dut, encoderRecord(0x00006655L, 2))

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0x11.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step(2)
      dut.io.out.bits.data.expect(0x11.U)

      dut.io.out.ready.poke(true.B)
      val expectedPrefix = Seq(0x11, 0x22, 0x33, 0x44)
      expectedPrefix.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(value.U)
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect(false.B)
        dut.clock.step()
      }

      dut.io.out.valid.expect(false.B)
      sendEncoderRecord(dut, 0)
      val expectedSuffix = Seq(0x55, 0x66)
      expectedSuffix.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(value.U)
        dut.io.out.bits.frameStart.expect(false.B)
        dut.io.out.bits.frameEnd.expect((index == 1).B)
        dut.clock.step()
      }
      dut.io.done.expect(true.B)
      dut.clock.step()
      dut.io.done.expect(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "serialize decoder masks and preserve zero-valued data bytes" in {
    test(new AmdZstdDecoderOutputAdapter) { dut =>
      dut.io.abort.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      sendDecoderRecord(
        dut,
        decoderRecord(BigInt("0706050403020100", 16), 0xff)
      )
      sendDecoderRecord(
        dut,
        decoderRecord(BigInt("0000000000000908", 16), 0x03)
      )

      val expectedPrefix = (0 until 8)
      expectedPrefix.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(value.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect(false.B)
        dut.clock.step()
      }

      sendDecoderRecord(dut, 0)
      Seq(8, 9).zipWithIndex.foreach { case (value, index) =>
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(value.U)
        dut.io.out.bits.frameStart.expect(false.B)
        dut.io.out.bits.frameEnd.expect((index == 1).B)
        dut.clock.step()
      }
      dut.io.done.expect(true.B)
    }
  }

  it should "reject noncontiguous decoder masks as an internal core fault" in {
    test(new AmdZstdDecoderOutputAdapter) { dut =>
      dut.io.abort.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      sendDecoderRecord(dut, decoderRecord(0x1234, 0x05))
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.InternalError)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "discard retained physical records on abort" in {
    test(new AmdZstdEncoderOutputAdapter) { dut =>
      dut.io.abort.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      sendEncoderRecord(dut, encoderRecord(0x04030201L, 4))
      dut.io.abort.poke(true.B)
      dut.clock.step()
      dut.io.abort.poke(false.B)
      dut.io.out.valid.expect(false.B)

      sendEncoderRecord(dut, encoderRecord(0x000000aaL, 1))
      sendEncoderRecord(dut, 0)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0xaa.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
    }
  }
}
