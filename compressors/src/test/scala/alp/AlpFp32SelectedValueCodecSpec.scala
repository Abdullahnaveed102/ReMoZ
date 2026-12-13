/*
 * ReMoZ | alp | AlpFp32SelectedValueCodecSpec
 *
 * - Preserve decimal exceptions and ALP-RD hits and misses exactly.
 */

package modularhwcomp.families.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32SelectedValueCodecSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "AlpFp32SelectedValueRoundTrip"

  private def pokeConfig(
      dut: AlpFp32SelectedValueRoundTrip,
      schemeRd: Boolean,
      factor: Int,
      exponent: Int,
      rightWidth: Int,
      leftWidth: Int,
      dictionary: Vector[Int],
      valid: Boolean = true
  ): Unit = {
    dut.io.cfg.bits.schemeRd.poke(schemeRd.B)
    dut.io.cfg.bits.factor.poke(factor.U)
    dut.io.cfg.bits.exponent.poke(exponent.U)
    dut.io.cfg.bits.rightBitWidth.poke(rightWidth.U)
    dut.io.cfg.bits.leftBitWidth.poke(leftWidth.U)
    dut.io.cfg.bits.dictionarySize.poke(dictionary.size.U)
    dut.io.cfg.bits.sampledValues.poke(32.U)
    dut.io.cfg.bits.isValid.poke(valid.B)
    for (index <- 0 until 8) {
      dut.io.cfg.bits.dictionary(index).poke(
        dictionary.lift(index).getOrElse(0).U)
    }
  }

  private def configure(
      dut: AlpFp32SelectedValueRoundTrip,
      schemeRd: Boolean,
      factor: Int = 0,
      exponent: Int = 0,
      rightWidth: Int = 0,
      leftWidth: Int = 0,
      dictionary: Vector[Int] = Vector.empty
  ): Unit = {
    var waited = 0
    while (!dut.io.cfg.ready.peek().litToBoolean) {
      dut.clock.step()
      waited += 1
      assert(waited < 20)
    }
    pokeConfig(
      dut, schemeRd, factor, exponent,
      rightWidth, leftWidth, dictionary)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfgError.expect(false.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def roundTripFrame(
      dut: AlpFp32SelectedValueRoundTrip,
      values: Vector[Long]
  ): Unit = {
    values.zipWithIndex.foreach { case (value, index) =>
      var waited = 0
      while (!dut.io.in.ready.peek().litToBoolean) {
        dut.clock.step()
        waited += 1
        assert(waited < 50)
      }
      dut.io.in.bits.storedBits.poke(value.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
      dut.io.in.bits.isValid.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.clock.step(10)
        cycles += 10
        assert(cycles < 2000)
      }
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.storedBits.expect(value.U)
      dut.io.out.bits.frameStart.expect((index == 0).B)
      dut.io.out.bits.frameEnd.expect((index == values.size - 1).B)

      val held = Vector(
        dut.io.out.bits.storedBits.peek().litValue,
        dut.io.out.bits.frameStart.peek().litValue,
        dut.io.out.bits.frameEnd.peek().litValue,
        dut.io.out.bits.isValid.peek().litValue)
      dut.clock.step(3)
      Vector(
        dut.io.out.bits.storedBits.peek().litValue,
        dut.io.out.bits.frameStart.peek().litValue,
        dut.io.out.bits.frameEnd.peek().litValue,
        dut.io.out.bits.isValid.peek().litValue) shouldBe held
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
    }
  }

  it should "preserve decimal exceptions and ALP-RD hits and misses exactly" in {
    test(new AlpFp32SelectedValueRoundTrip)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      // Invalid mixed-scheme state must be rejected atomically by both sides.
      pokeConfig(
        dut,
        schemeRd = false,
        factor = 7,
        exponent = 8,
        rightWidth = 23,
        leftWidth = 0,
        dictionary = Vector.empty)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.cfgError.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      configure(
        dut,
        schemeRd = false,
        factor = 7,
        exponent = 8)
      val decimal = Vector(
        0xc0a00000L, // -5.0, normally decimal encodable
        0x3fc00000L, // 1.5
        0x00000000L, // +0
        0x80000000L, // -0 raw exception
        0x7f800000L, // +infinity raw exception
        0x7fc12345L  // NaN payload raw exception
      )
      roundTripFrame(dut, decimal)

      configure(
        dut,
        schemeRd = true,
        rightWidth = 23,
        leftWidth = 1,
        dictionary = Vector(126, 125))
      val rightMask = (1L << 23) - 1L
      val rd = Vector(
        (126L << 23) | 0x12345L,
        (125L << 23) | rightMask,
        (124L << 23) | 0x54321L, // explicit dictionary miss
        (255L << 23) | 0x76543L  // special FP32 stored pattern is still exact
      )
      roundTripFrame(dut, rd)
    }
  }
}
