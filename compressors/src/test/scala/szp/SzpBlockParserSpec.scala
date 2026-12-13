/*
 * ReMoZ | szp | SzpBlockParserSpec
 *
 * - Recover a short final block exactly.
 * - Reject nonzero low padding in the final magnitude byte.
 */

package modularhwcomp.formats.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.SzpSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

/** Validates count-derived block sizes, payload recovery, and padding errors. */
class SzpBlockParserSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpBlockParser"

  private def configure(dut: SzpBlockParser, sourceCount: Int, blockSize: Int): Unit = {
    dut.io.cfg.bits.frameId.poke(6.U)
    dut.io.cfg.bits.sourceItemCount.poke(sourceCount.U)
    dut.io.cfg.bits.blockSize.poke(blockSize.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  it should "recover a short final block exactly" in {
    test(new SzpBlockParser(4)) { dut =>
      val signs = Seq(false, true, false)
      val magnitudes = Seq[BigInt](0x101, 0x055, 0x1ff)
      val width = 9
      val signBytes = SzpSimpleIntGolden.packSigns(signs)
      val magnitudeBytes = SzpSimpleIntGolden.packMagnitudes(magnitudes, width)
      val bytes = Seq(width) ++ signBytes ++ magnitudeBytes
      configure(dut, sourceCount = 4, blockSize = 4)

      bytes.indices.foreach { index =>
        dut.io.in.bits.data.poke(bytes(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke(false.B)
        dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
        dut.io.in.valid.poke(true.B)
        withClue(s"before byte $index value=${bytes(index)}: ") {
          dut.io.in.ready.expect(true.B)
          dut.io.error.valid.expect(false.B)
        }
        dut.clock.step()
        assert(!dut.io.error.valid.peek().litToBoolean,
          s"parser error after byte $index value=${bytes(index)} bytes=$bytes")
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.tag.itemCount.expect(3.U)
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      dut.io.out.bits.bitWidth.expect(width.U)
      dut.io.out.bits.signPayload.expect(SzpSimpleIntGolden.bytesToBigInt(signBytes).U)
      dut.io.out.bits.magnitudePayload.expect(
        SzpSimpleIntGolden.bytesToBigInt(magnitudeBytes).U)
    }
  }

  it should "reject nonzero low padding in the final magnitude byte" in {
    test(new SzpBlockParser(4)) { dut =>
      configure(dut, sourceCount = 2, blockSize = 4)
      val bytes = Seq(1, 0, 0x81)
      var sawError = false
      bytes.indices.foreach { index =>
        dut.io.in.bits.data.poke(bytes(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke(false.B)
        dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
        dut.io.in.valid.poke(true.B)
        if (dut.io.error.valid.peek().litToBoolean) sawError = true
        dut.clock.step()
        if (dut.io.error.valid.peek().litToBoolean) sawError = true
      }
      assert(sawError)
      dut.io.out.valid.expect(false.B)
    }
  }
}
