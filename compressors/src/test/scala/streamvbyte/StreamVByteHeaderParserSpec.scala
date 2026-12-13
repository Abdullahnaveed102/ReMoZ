/*
 * ReMoZ | streamvbyte | StreamVByteHeaderParserSpec
 *
 * - Recover a nonempty header and hold it under backpressure.
 * - Accept ignored reserved fields and an exactly empty frame.
 */

package modularhwcomp.formats.streamvbyte

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Covers exact recovery, output stalls, and malformed header/framing cases. */
class StreamVByteHeaderParserSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteHeaderParser"

  private def header(bits: Int, count: BigInt): Seq[Int] =
    Seq('S', 'V', 'B', 'I').map(_.toInt) ++ Seq(1, bits, 0, 0) ++
      (0 until 8).map(index => ((count >> (8 * index)) & 0xff).toInt)

  private def driveByte(
      dut: StreamVByteHeaderParser,
      value: Int,
      index: Int,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.data.poke(value.U)
    dut.io.in.bits.nBytes.poke(1.U)
    dut.io.in.bits.frameStart.poke((index == 0).B)
    dut.io.in.bits.frameEnd.poke(end.B)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "recover a nonempty header and hold it under backpressure" in {
    test(new StreamVByteHeaderParser(sampleBits = 32)) { dut =>
      dut.io.out.ready.poke(false.B)
      val count = BigInt("123456789", 16)
      header(32, count).zipWithIndex.foreach { case (value, index) =>
        driveByte(dut, value, index, end = false)
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.elementBits.expect(32.U)
      dut.io.out.bits.sourceItemCount.expect(count.U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step(2)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "accept ignored reserved fields and an exactly empty frame" in {
    test(new StreamVByteHeaderParser(sampleBits = 16)) { dut =>
      dut.io.out.ready.poke(true.B)
      val bytes = header(16, 0).updated(6, 0xa5).updated(7, 0x5a)
      bytes.zipWithIndex.foreach { case (value, index) =>
        driveByte(dut, value, index, end = index == 15)
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.sourceItemCount.expect(0.U)
      dut.clock.step()
    }
  }

  it should "reject corrupted identity and premature frame termination" in {
    test(new StreamVByteHeaderParser(sampleBits = 32)) { dut =>
      dut.io.out.ready.poke(true.B)
      driveByte(dut, 'X'.toInt, index = 0, end = false)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)

      val bytes = header(32, 4)
      bytes.take(8).zipWithIndex.foreach { case (value, index) =>
        driveByte(dut, value, index, end = index == 7)
      }
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
