/*
 * ReMoZ | streamvbyte | StreamVByteWidthClassifierSpec
 *
 * - Classify all 32-bit width boundaries exactly.
 * - Zero invalid lanes in a stalled 16-bit final group.
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks every byte-width boundary, partial groups, padding, and stalls. */
class StreamVByteWidthClassifierSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteWidthClassifier"

  private def drive(
      dut: StreamVByteWidthClassifier,
      values: Seq[BigInt],
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.nSamples.poke(values.size.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    for (index <- 0 until 4) {
      dut.io.in.bits.samples(index).poke(
        if (index < values.size) values(index).U else ((BigInt(1) << dut.valueBits) - 1).U
      )
    }
    dut.io.in.valid.poke(true.B)
  }

  it should "classify all 32-bit width boundaries exactly" in {
    test(new StreamVByteWidthClassifier(valueBits = 32)) { dut =>
      dut.io.out.ready.poke(true.B)

      drive(dut, Seq[BigInt](0, 255, 256, 65535), start = true, end = false)
      Seq(0, 0, 1, 1).zipWithIndex.foreach { case (code, index) =>
        dut.io.out.bits.codes(index).expect(code.U)
      }
      dut.io.out.bits.dataBytes.expect(6.U)
      dut.clock.step()

      drive(dut,
        Seq[BigInt](65536, 16777215, 16777216, BigInt("ffffffff", 16)),
        start = false, end = true)
      Seq(2, 2, 3, 3).zipWithIndex.foreach { case (code, index) =>
        dut.io.out.bits.codes(index).expect(code.U)
      }
      dut.io.out.bits.dataBytes.expect(14.U)
      dut.clock.step()
    }
  }

  it should "zero invalid lanes in a stalled 16-bit final group" in {
    test(new StreamVByteWidthClassifier(valueBits = 16)) { dut =>
      drive(dut, Seq[BigInt](0, 256, 65535), start = true, end = true)
      dut.io.out.ready.poke(false.B)

      dut.io.out.valid.expect(true.B)
      Seq(0, 1, 1, 0).zipWithIndex.foreach { case (code, index) =>
        dut.io.out.bits.codes(index).expect(code.U)
      }
      Seq(0, 256, 65535, 0).zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.values(index).expect(value.U)
      }
      dut.io.out.bits.dataBytes.expect(5.U)
      dut.clock.step(3)
      dut.io.out.bits.dataBytes.expect(5.U)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
