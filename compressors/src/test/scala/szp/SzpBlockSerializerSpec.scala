/*
 * ReMoZ | szp | SzpBlockSerializerSpec
 *
 * - Emit width, signs, and magnitude bytes in exact order under stalls.
 * - Emit only one width byte for a zero-delta block.
 */

package modularhwcomp.formats.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.SzpSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Compares serialized sign/magnitude records with the independent model. */
class SzpBlockSerializerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpBlockSerializer"

  it should "emit width, signs, and magnitude bytes in exact order under stalls" in {
    test(new SzpBlockSerializer(4)) { dut =>
      val signs = Seq(false, true, false)
      val magnitudes = Seq[BigInt](0x101, 0x055, 0x1ff)
      val width = 9
      val signBytes = SzpSimpleIntGolden.packSigns(signs)
      val magnitudeBytes = SzpSimpleIntGolden.packMagnitudes(magnitudes, width)
      val expected = Seq(width) ++ signBytes ++ magnitudeBytes

      dut.io.in.bits.tag.frameId.poke(2.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(3.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.bitWidth.poke(width.U)
      dut.io.in.bits.signBytes.poke(signBytes.size.U)
      dut.io.in.bits.signPayload.poke(SzpSimpleIntGolden.bytesToBigInt(signBytes).U)
      dut.io.in.bits.magnitudeBytes.poke(magnitudeBytes.size.U)
      dut.io.in.bits.magnitudePayload.poke(
        SzpSimpleIntGolden.bytesToBigInt(magnitudeBytes).U)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < expected.size) {
        dut.io.out.ready.poke((cycles % 2 == 0).B)
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
          dut.io.out.bits.frameEnd.expect((observed.size == expected.size).B)
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toSeq == expected)
    }
  }

  it should "emit only one width byte for a zero-delta block" in {
    test(new SzpBlockSerializer(4)) { dut =>
      dut.io.in.bits.tag.frameId.poke(2.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(4.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.bitWidth.poke(0.U)
      dut.io.in.bits.signBytes.poke(0.U)
      dut.io.in.bits.signPayload.poke(0.U)
      dut.io.in.bits.magnitudeBytes.poke(0.U)
      dut.io.in.bits.magnitudePayload.poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(0.U)
      dut.io.out.bits.frameEnd.expect(true.B)
    }
  }

  it should "accept the maximum 255-item format block without count overflow" in {
    test(new SzpBlockSerializer(255)) { dut =>
      dut.io.in.bits.tag.frameId.poke(2.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(255.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.bitWidth.poke(1.U)
      dut.io.in.bits.signBytes.poke(32.U)
      dut.io.in.bits.signPayload.poke(0.U)
      dut.io.in.bits.magnitudeBytes.poke(32.U)
      dut.io.in.bits.magnitudePayload.poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(1.U)
    }
  }
}
