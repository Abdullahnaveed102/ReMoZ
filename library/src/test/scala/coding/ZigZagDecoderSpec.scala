/*
 * ReMoZ | coding | ZigZagDecoderSpec
 *
 * - Invert the complete signed 33-bit ZigZag range.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCodeBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies exact inverse mapping across the complete directed value set. */
class ZigZagDecoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZigZagDecoder"

  it should "invert the complete signed 33-bit ZigZag range" in {
    test(new ZigZagDecoder(codeBits = 33)) { dut =>
      val signedValues = Seq[BigInt](0, -1, 1, -2, 2, -(BigInt(1) << 32), (BigInt(1) << 32) - 1)
      val encoded = signedValues.map { value =>
        if (value >= 0) value << 1 else ((-value) << 1) - 1
      }

      dut.io.out.ready.poke(true.B)
      encoded.indices.foreach { index =>
        pokeCodeBeat(
          dut.io.in.bits,
          encoded(index),
          start = index == 0,
          end = index == encoded.size - 1
        )
        dut.io.in.valid.poke(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.codes(0).expect(signedBits(signedValues(index), 33).U)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
