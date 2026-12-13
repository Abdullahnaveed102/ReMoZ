/*
 * ReMoZ | streamvbyte | StreamVByteValueAssemblerSpec
 *
 * - Join independently arriving control and data under output stalls.
 * - Recover a partial final 16-bit group without padding lanes.
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Exercises value recovery, independent input arrival, and pair validation. */
class StreamVByteValueAssemblerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteValueAssembler"

  private def pack(values: Seq[BigInt], codes: Seq[Int]): BigInt = {
    var payload = BigInt(0)
    var byteOffset = 0
    values.zip(codes).foreach { case (value, code) =>
      val bytes = code + 1
      val mask = (BigInt(1) << (bytes * 8)) - 1
      payload |= (value & mask) << (byteOffset * 8)
      byteOffset += bytes
    }
    payload
  }

  private def driveControl(
      dut: StreamVByteValueAssembler,
      codes: Seq[Int],
      count: Int,
      bytes: Int,
      start: Boolean = true,
      end: Boolean = true
  ): Unit = {
    (codes.padTo(4, 0)).zipWithIndex.foreach { case (code, index) =>
      dut.io.control.bits.codes(index).poke(code.U)
    }
    dut.io.control.bits.nValues.poke(count.U)
    dut.io.control.bits.dataBytes.poke(bytes.U)
    dut.io.control.bits.frameStart.poke(start.B)
    dut.io.control.bits.frameEnd.poke(end.B)
    dut.io.control.valid.poke(true.B)
  }

  private def driveData(
      dut: StreamVByteValueAssembler,
      payload: BigInt,
      count: Int,
      bytes: Int,
      start: Boolean = true,
      end: Boolean = true
  ): Unit = {
    dut.io.data.bits.payload.poke(payload.U)
    dut.io.data.bits.nBytes.poke(bytes.U)
    dut.io.data.bits.nValues.poke(count.U)
    dut.io.data.bits.frameStart.poke(start.B)
    dut.io.data.bits.frameEnd.poke(end.B)
    dut.io.data.valid.poke(true.B)
  }

  it should "join independently arriving control and data under output stalls" in {
    test(new StreamVByteValueAssembler(valueBits = 32)) { dut =>
      val values = Seq(BigInt("7f", 16), BigInt("1234", 16),
        BigInt("abcdef", 16), BigInt("deadbeef", 16))
      val codes = Seq(0, 1, 2, 3)

      dut.io.data.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      driveControl(dut, codes, count = 4, bytes = 10, end = false)
      dut.io.control.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step(2)

      driveData(dut, pack(values, codes), count = 4, bytes = 10, end = false)
      dut.io.out.valid.expect(true.B)
      dut.io.control.ready.expect(false.B)
      dut.io.data.ready.expect(false.B)
      values.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.samples(index).expect(value.U)
      }
      dut.io.out.bits.nSamples.expect(4.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step(2)

      dut.io.out.ready.poke(true.B)
      dut.io.control.ready.expect(true.B)
      dut.io.data.ready.expect(true.B)
      dut.clock.step()
    }
  }

  it should "recover a partial final 16-bit group without padding lanes" in {
    test(new StreamVByteValueAssembler(valueBits = 16)) { dut =>
      val values = Seq(BigInt("12", 16), BigInt("1234", 16), BigInt("ff", 16))
      val codes = Seq(0, 1, 0)

      dut.io.out.ready.poke(true.B)
      driveControl(dut, codes, count = 3, bytes = 4, start = false, end = true)
      driveData(dut, pack(values, codes), count = 3, bytes = 4,
        start = false, end = true)

      dut.io.out.valid.expect(true.B)
      values.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.samples(index).expect(value.U)
      }
      dut.io.out.bits.samples(3).expect(0.U)
      dut.io.out.bits.nSamples.expect(3.U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
    }
  }

  it should "consume and classify malformed control-data pairs" in {
    test(new StreamVByteValueAssembler(valueBits = 32)) { dut =>
      val codes = Seq(0, 1, 2, 3)
      val payload = pack(Seq(1, 0x1234, 0xabcdef, BigInt("deadbeef", 16)), codes)
      dut.io.out.ready.poke(false.B)

      driveControl(dut, codes, count = 4, bytes = 10)
      driveData(dut, payload, count = 4, bytes = 9)
      dut.io.out.valid.expect(false.B)
      dut.io.control.ready.expect(true.B)
      dut.io.data.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.LengthMismatch)
      dut.clock.step()

      driveControl(dut, codes, count = 4, bytes = 10, start = true, end = true)
      driveData(dut, payload, count = 3, bytes = 10, start = false, end = true)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      driveControl(dut, codes, count = 4, bytes = 10)
      driveData(dut, payload | (BigInt(1) << 80), count = 4, bytes = 10)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()
    }
  }
}
