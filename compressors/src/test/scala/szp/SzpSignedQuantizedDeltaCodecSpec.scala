/*
 * ReMoZ | szp | SzpSignedQuantizedDeltaCodecSpec
 *
 * - Encode signed indices including the complete adjacent range.
 * - Recover the complete signed sequence and reject overflow.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Full signed-range and reciprocal tests for upstream SZp index deltas. */
class SzpSignedQuantizedDeltaCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {

  private val Mask32 = (BigInt(1) << 32) - 1
  private val Mask33 = (BigInt(1) << 33) - 1

  behavior of "SzpSignedQuantizedDeltaEncoder"

  it should "encode signed indices including the complete adjacent range" in {
    test(new SzpSignedQuantizedDeltaEncoder) { dut =>
      val values = Seq(0, -1, Int.MaxValue, Int.MinValue, 17)
      val expected = Seq(
        BigInt(0), BigInt(-1), BigInt(Int.MaxValue) + 1,
        BigInt(Int.MinValue) - BigInt(Int.MaxValue),
        BigInt(17) - BigInt(Int.MinValue)
      ).map(_ & Mask33)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      val observed = ArrayBuffer.empty[BigInt]
      values.indices.foreach { index =>
        dut.io.in.bits.codes(0).poke((BigInt(values(index)) & Mask32).U)
        dut.io.in.bits.nCodes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == values.length).B)
        dut.io.in.valid.poke(true.B)
        if (dut.io.out.valid.peek().litToBoolean)
          observed += dut.io.out.bits.codes(0).peek().litValue
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      assert(observed.toSeq == expected)
    }
  }

  behavior of "SzpSignedQuantizedDeltaDecoder"

  it should "recover the complete signed sequence and reject overflow" in {
    test(new SzpSignedQuantizedDeltaDecoder) { dut =>
      val deltas = Seq(BigInt(0), BigInt(-1),
        BigInt(Int.MaxValue) + 1,
        BigInt(Int.MinValue) - BigInt(Int.MaxValue),
        BigInt(17) - BigInt(Int.MinValue))
      val expected = Seq(0, -1, Int.MaxValue, Int.MinValue, 17)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      deltas.indices.foreach { index =>
        dut.io.in.bits.codes(0).poke((deltas(index) & Mask33).U)
        dut.io.in.bits.nCodes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == deltas.length).B)
        dut.io.in.valid.poke(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.codes(0).expect((BigInt(expected(index)) & Mask32).U)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)

      dut.io.in.bits.codes(0).poke(BigInt(Int.MaxValue).U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.bits.codes(0).poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
      dut.clock.step()
    }
  }
}
