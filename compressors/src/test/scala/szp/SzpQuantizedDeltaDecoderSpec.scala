/*
 * ReMoZ | szp | SzpQuantizedDeltaDecoderSpec
 *
 * - Reconstruct a complete quantized frame.
 * - Reject a delta that makes the reconstruction negative.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.signedBits
import org.scalatest.flatspec.AnyFlatSpec

/** Checks exact accumulation and signed-positive range rejection. */
class SzpQuantizedDeltaDecoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpQuantizedDeltaDecoder"

  it should "reconstruct a complete quantized frame" in {
    test(new SzpQuantizedDeltaDecoder) { dut =>
      val deltas = Seq[BigInt](100, -10, 0, 60, -150)
      val expected = Seq[BigInt](100, 90, 90, 150, 0)
      dut.io.out.ready.poke(true.B)
      deltas.indices.foreach { index =>
        dut.io.in.bits.codes(0).poke(signedBits(deltas(index), 33).U)
        dut.io.in.bits.nCodes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == deltas.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.codes(0).expect(expected(index).U)
        dut.clock.step()
      }
    }
  }

  it should "reject a delta that makes the reconstruction negative" in {
    test(new SzpQuantizedDeltaDecoder) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.codes(0).poke(signedBits(-1, 33).U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
    }
  }
}
