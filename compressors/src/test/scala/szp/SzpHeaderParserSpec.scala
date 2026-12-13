/*
 * ReMoZ | szp | SzpHeaderParserSpec
 *
 * - Parse all fields and preserve body continuation.
 * - Require the header to end a one-value frame.
 */

package modularhwcomp.formats.szp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.SzpSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

/** Checks valid fields, single-value termination, and malformed-header rejection. */
class SzpHeaderParserSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpHeaderParser"

  private val header = Seq(16, 4) ++
    SzpSimpleIntGolden.u32le(3) ++ SzpSimpleIntGolden.u32le(2) ++
    SzpSimpleIntGolden.u32le(123)

  private def configure(dut: SzpHeaderParser, count: Int): Unit = {
    dut.io.cfg.bits.frameId.poke(8.U)
    dut.io.cfg.bits.sourceItemCount.poke(count.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  it should "parse all fields and preserve body continuation" in {
    test(new SzpHeaderParser(16, 8)) { dut =>
      configure(dut, count = 5)
      header.indices.foreach { index =>
        dut.io.in.bits.data.poke(header(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.elementBits.expect(16.U)
      dut.io.out.bits.blockSize.expect(4.U)
      dut.io.out.bits.errNumer.expect(3.U)
      dut.io.out.bits.errDenom.expect(2.U)
      dut.io.out.bits.firstQuant.expect(123.U)
    }
  }

  it should "require the header to end a one-value frame" in {
    test(new SzpHeaderParser(16, 8)) { dut =>
      configure(dut, count = 1)
      header.indices.foreach { index =>
        dut.io.in.bits.data.poke(header(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == header.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(true.B)
    }
  }

  it should "reject zero denominators and negative q0" in {
    Seq(header.updated(6, 0).updated(7, 0).updated(8, 0).updated(9, 0),
      header.updated(13, 0x80)).foreach { malformed =>
      test(new SzpHeaderParser(16, 8)) { dut =>
        configure(dut, count = 2)
        var sawError = false
        malformed.indices.foreach { index =>
          dut.io.in.bits.data.poke(malformed(index).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke(false.B)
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
}
