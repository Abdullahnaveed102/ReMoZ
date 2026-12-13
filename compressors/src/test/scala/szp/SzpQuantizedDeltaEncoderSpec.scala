/*
 * ReMoZ | szp | SzpQuantizedDeltaEncoderSpec
 *
 * - Emit the first index directly and exact later differences.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.signedBits
import org.scalatest.flatspec.AnyFlatSpec

/** Exercises q0 forwarding and positive/negative quantized deltas. */
class SzpQuantizedDeltaEncoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpQuantizedDeltaEncoder"

  it should "emit the first index directly and exact later differences" in {
    test(new SzpQuantizedDeltaEncoder) { dut =>
      val values = Seq[BigInt](100, 90, 90, 150, 0)
      val expected = Seq[BigInt](100, -10, 0, 60, -150)
      dut.io.out.ready.poke(true.B)

      values.indices.foreach { index =>
        dut.io.in.bits.codes(0).poke(values(index).U)
        dut.io.in.bits.nCodes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.io.out.bits.codes(0).expect(signedBits(expected(index), 33).U)
        dut.clock.step()
      }
    }
  }
}
