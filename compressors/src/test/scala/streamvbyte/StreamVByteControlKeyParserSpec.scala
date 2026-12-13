/*
 * ReMoZ | streamvbyte | StreamVByteControlKeyParserSpec
 *
 * - Recover full and partial 32-bit keys under backpressure.
 * - Reject nonzero unused fields in a partial key.
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Covers valid key recovery and each malformed control condition in this slice. */
class StreamVByteControlKeyParserSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteControlKeyParser"

  private def drive(
      dut: StreamVByteControlKeyParser,
      key: Int,
      count: Int,
      start: Boolean = true,
      end: Boolean = true
  ): Unit = {
    dut.io.in.bits.key.poke(key.U)
    dut.io.in.bits.nValues.poke(count.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    dut.io.in.valid.poke(true.B)
  }

  it should "recover full and partial 32-bit keys under backpressure" in {
    test(new StreamVByteControlKeyParser(valueBits = 32)) { dut =>
      drive(dut, key = 0xe4, count = 4, end = false)
      dut.io.out.ready.poke(false.B)

      Seq(0, 1, 2, 3).zipWithIndex.foreach { case (code, index) =>
        dut.io.out.bits.codes(index).expect(code.U)
      }
      dut.io.out.bits.dataBytes.expect(10.U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step(2)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      drive(dut, key = 0x13, count = 3, start = false, end = true)
      Seq(3, 0, 1, 0).zipWithIndex.foreach { case (code, index) =>
        dut.io.out.bits.codes(index).expect(code.U)
      }
      dut.io.out.bits.dataBytes.expect(7.U)
      dut.clock.step()
    }
  }

  it should "reject nonzero unused fields in a partial key" in {
    test(new StreamVByteControlKeyParser(valueBits = 32)) { dut =>
      dut.io.out.ready.poke(false.B)
      drive(dut, key = 0x10, count = 2)

      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()

      drive(dut, key = 0x13, count = 3, start = true, end = false)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
    }
  }

  it should "reject over-wide codes for a 16-bit stream and an empty group" in {
    test(new StreamVByteControlKeyParser(valueBits = 16)) { dut =>
      dut.io.out.ready.poke(true.B)

      drive(dut, key = 0x55, count = 4, end = false)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.dataBytes.expect(8.U)
      for (index <- 0 until 4) dut.io.out.bits.codes(index).expect(1.U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()

      drive(dut, key = 0x02, count = 1)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()

      drive(dut, key = 0, count = 0)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
    }
  }
}
