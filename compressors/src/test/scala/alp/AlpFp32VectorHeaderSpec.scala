/*
 * ReMoZ | alp | AlpFp32VectorHeaderSpec
 *
 * - Serialize both vector-prefix alternatives byte exactly.
 * - Parse both alternatives and reject nonzero reserved data.
 */

package modularhwcomp.formats.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32VectorHeaderSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "ALP1 vector header"

  private val decimal = Vector(
    7, 8, 4, 0, 0xfb, 0xff, 0xff, 0xff, 4, 0)
  private val rd = Vector(4, 0)

  private def drive(
      dut: AlpFp32VectorHeaderSerializer,
      schemeRd: Boolean): Unit = {
    dut.io.in.bits.schemeRd.poke(schemeRd.B)
    dut.io.in.bits.factor.poke((if (schemeRd) 0 else 7).U)
    dut.io.in.bits.exponent.poke((if (schemeRd) 0 else 8).U)
    dut.io.in.bits.bitWidth.poke((if (schemeRd) 0 else 4).U)
    dut.io.in.bits.baseBits.poke(
      (if (schemeRd) 0L else ((-5L) & 0xffffffffL)).U)
    dut.io.in.bits.exceptionCount.poke(4.U)
    dut.io.in.bits.isValid.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def collect(
      dut: AlpFp32VectorHeaderSerializer,
      expected: Vector[Int]): Unit = {
    for (index <- expected.indices) {
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(expected(index).U)
      dut.io.out.bits.nBytes.expect(1.U)
      dut.io.out.bits.frameStart.expect((index == 0).B)
      dut.io.out.bits.frameEnd.expect((index == expected.size - 1).B)
      if (index == 1) {
        dut.clock.step(2)
        dut.io.out.bits.data.expect(expected(index).U)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
    }
  }

  it should "serialize both vector-prefix alternatives byte exactly" in {
    test(new AlpFp32VectorHeaderSerializer)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      drive(dut, schemeRd = false)
      collect(dut, decimal)
      drive(dut, schemeRd = true)
      collect(dut, rd)

      // A decimal factor above its exponent is rejected terminally.
      dut.io.in.bits.schemeRd.poke(false.B)
      dut.io.in.bits.factor.poke(9.U)
      dut.io.in.bits.exponent.poke(8.U)
      dut.io.in.bits.bitWidth.poke(4.U)
      dut.io.in.bits.baseBits.poke(0.U)
      dut.io.in.bits.exceptionCount.poke(0.U)
      dut.io.in.bits.isValid.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }

  private def configure(
      dut: AlpFp32VectorHeaderParser,
      schemeRd: Boolean): Unit = {
    dut.io.cfg.bits.schemeRd.poke(schemeRd.B)
    dut.io.cfg.bits.isValid.poke(true.B)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def feed(
      dut: AlpFp32VectorHeaderParser,
      bytes: Vector[Int]): Unit = {
    for (index <- bytes.indices) {
      dut.io.in.bits.data.poke(bytes(index).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
  }

  private def consume(dut: AlpFp32VectorHeaderParser): Unit = {
    dut.clock.step()
    dut.io.out.valid.expect(true.B)
    dut.clock.step(2)
    dut.io.out.valid.expect(true.B)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
  }

  it should "parse both alternatives and reject nonzero reserved data" in {
    test(new AlpFp32VectorHeaderParser)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      configure(dut, schemeRd = false)
      feed(dut, decimal)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.schemeRd.expect(false.B)
      dut.io.out.bits.factor.expect(7.U)
      dut.io.out.bits.exponent.expect(8.U)
      dut.io.out.bits.bitWidth.expect(4.U)
      dut.io.out.bits.baseBits.expect(((-5L) & 0xffffffffL).U)
      dut.io.out.bits.exceptionCount.expect(4.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      configure(dut, schemeRd = true)
      feed(dut, rd)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.schemeRd.expect(true.B)
      dut.io.out.bits.exceptionCount.expect(4.U)
      dut.io.out.bits.factor.expect(0.U)
      dut.io.out.bits.baseBits.expect(0.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      configure(dut, schemeRd = false)
      feed(dut, decimal.updated(3, 1))
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
