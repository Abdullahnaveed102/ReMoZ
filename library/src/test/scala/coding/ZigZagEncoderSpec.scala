/*
 * ReMoZ | coding | ZigZagEncoderSpec
 *
 * - Place small positive and negative magnitudes next to each other.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCodeBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies the signed-to-unsigned mapping at small and full-width boundaries. */
class ZigZagEncoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZigZagEncoder"

  it should "place small positive and negative magnitudes next to each other" in {
    test(new ZigZagEncoder(codeBits = 33)) { dut =>
      val values = Seq[BigInt](0, -1, 1, -2, 2, -(BigInt(1) << 32), (BigInt(1) << 32) - 1)
      val expected = values.map { value =>
        if (value >= 0) value << 1 else ((-value) << 1) - 1
      }

      dut.io.out.ready.poke(true.B)
      values.indices.foreach { index =>
        pokeCodeBeat(
          dut.io.in.bits,
          signedBits(values(index), 33),
          start = index == 0,
          end = index == values.size - 1
        )
        dut.io.in.valid.poke(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.codes(0).expect(expected(index).U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index == values.size - 1).B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
