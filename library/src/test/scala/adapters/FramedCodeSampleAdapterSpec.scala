/*
 * ReMoZ | adapters | FramedCodeSampleAdapterSpec
 *
 * - Preserve 64-bit signed-code patterns and markers under stalls.
 * - Reject malformed code metadata and recover on a fresh frame.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Exercises exact bits, framed ordering, stalls, and malformed-frame recovery. */
class FramedCodeSampleAdapterSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "FramedCodeToSampleAdapter"

  it should "preserve 64-bit signed-code patterns and markers under stalls" in {
    test(new FramedCodeToSampleAdapter(64)) { dut =>
      val values = Seq(
        BigInt("0000000000000000", 16),
        BigInt("ffffffffffffffff", 16),
        BigInt("8000000000000001", 16),
        BigInt("0123456789abcdef", 16))
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      values.indices.foreach { index =>
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.codes(0).poke(values(index).U)
        dut.io.in.bits.nCodes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        for (_ <- 0 until 3) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.samples(0).expect(values(index).U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == values.size - 1).B)
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }

  it should "reject malformed code metadata and recover on a fresh frame" in {
    test(new FramedCodeToSampleAdapter(64)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.codes(0).poke(3.U)
      dut.io.in.bits.nCodes.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)

      dut.io.in.bits.codes(0).poke("hfeedfacecafebeef".U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect("hfeedfacecafebeef".U)
      dut.clock.step()
    }
  }

  behavior of "FramedSampleToCodeAdapter"

  it should "preserve exact scalar bits through the reciprocal envelope" in {
    test(new FramedSampleToCodeAdapter(64)) { dut =>
      val value = BigInt("89abcdef01234567", 16)
      dut.io.out.ready.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke(value.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.codes(0).expect(value.U)
      dut.io.out.bits.nCodes.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step(4)
      dut.io.out.bits.codes(0).expect(value.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }
}
