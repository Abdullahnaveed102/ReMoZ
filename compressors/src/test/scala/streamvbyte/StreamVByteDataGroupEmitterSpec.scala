/*
 * ReMoZ | streamvbyte | StreamVByteDataGroupEmitterSpec
 *
 * - Match the reference byte sequence through output stalls.
 * - Emit the complete sixteen-byte maximum group.
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies exact little-endian payloads, all legal sizes, padding, and stalls. */
class StreamVByteDataGroupEmitterSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteDataGroupEmitter"

  private def goldenPayload(values: Seq[BigInt], codes: Seq[Int]): BigInt = {
    var payload = BigInt(0)
    var shift = 0
    values.zip(codes).foreach { case (value, code) =>
      payload |= value << shift
      shift += (code + 1) * 8
    }
    payload
  }

  private def drive(
      dut: StreamVByteDataGroupEmitter,
      values: Seq[BigInt],
      codes: Seq[Int],
      key: Int,
      dataBytes: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.key.poke(key.U)
    dut.io.in.bits.nValues.poke(values.size.U)
    dut.io.in.bits.dataBytes.poke(dataBytes.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    for (index <- 0 until 4) {
      dut.io.in.bits.values(index).poke(if (index < values.size) values(index).U else 0.U)
      dut.io.in.bits.codes(index).poke(if (index < codes.size) codes(index).U else 0.U)
    }
    dut.io.in.valid.poke(true.B)
  }

  it should "match the reference byte sequence through output stalls" in {
    test(new StreamVByteDataGroupEmitter(valueBits = 32)) { dut =>
      val values = Seq[BigInt](0x12, 0x3456, 0x789abc, BigInt("def01234", 16))
      val codes = Seq(0, 1, 2, 3)
      drive(dut, values, codes, key = 0xe4, dataBytes = 10,
        start = true, end = false)
      dut.io.out.ready.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.payload.expect(goldenPayload(values, codes).U)
      dut.io.out.bits.nBytes.expect(10.U)
      dut.io.out.bits.key.expect("he4".U)
      dut.clock.step(3)
      dut.io.out.bits.payload.expect(goldenPayload(values, codes).U)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "emit the complete sixteen-byte maximum group" in {
    test(new StreamVByteDataGroupEmitter(valueBits = 32)) { dut =>
      val values = Seq.fill(4)(BigInt("ffffffff", 16))
      val codes = Seq.fill(4)(3)
      dut.io.out.ready.poke(true.B)
      drive(dut, values, codes, key = 0xff, dataBytes = 16,
        start = true, end = true)

      dut.io.out.bits.payload.expect(((BigInt(1) << 128) - 1).U)
      dut.io.out.bits.nBytes.expect(16.U)
      dut.clock.step()
    }
  }

  it should "pack a partial 16-bit final group without padding bytes" in {
    test(new StreamVByteDataGroupEmitter(valueBits = 16)) { dut =>
      val values = Seq[BigInt](255, 256, 65535)
      val codes = Seq(0, 1, 1)
      dut.io.out.ready.poke(true.B)
      drive(dut, values, codes, key = 0x14, dataBytes = 5,
        start = true, end = true)

      dut.io.out.bits.payload.expect(goldenPayload(values, codes).U)
      dut.io.out.bits.nBytes.expect(5.U)
      dut.io.out.bits.nValues.expect(3.U)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
    }
  }
}
