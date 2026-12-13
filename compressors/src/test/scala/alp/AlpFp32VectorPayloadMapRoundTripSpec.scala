/*
 * ReMoZ | alp | AlpFp32VectorPayloadMapRoundTripSpec
 *
 * - Preserve all selected decimal and RD records exactly.
 */

package modularhwcomp.families.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32VectorPayloadMapRoundTripSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "AlpFp32VectorPayloadMapRoundTrip"

  private def configure(
      dut: AlpFp32VectorPayloadMapRoundTrip,
      schemeRd: Boolean): Unit = {
    val cfg = dut.io.cfg.bits
    cfg.schemeRd.poke(schemeRd.B)
    cfg.factor.poke((if (schemeRd) 0 else 7).U)
    cfg.exponent.poke((if (schemeRd) 0 else 8).U)
    cfg.rightBitWidth.poke((if (schemeRd) 23 else 0).U)
    cfg.leftBitWidth.poke((if (schemeRd) 1 else 0).U)
    cfg.dictionarySize.poke((if (schemeRd) 2 else 0).U)
    for (index <- 0 until 8) {
      val value =
        if (schemeRd && index == 0) 126
        else if (schemeRd && index == 1) 125
        else 0
      cfg.dictionary(index).poke(value.U)
    }
    cfg.replacementBits.poke(
      (if (schemeRd) 0L else ((-4L) & 0xffffffffL)).U)
    cfg.baseBits.poke(
      (if (schemeRd) 0L else ((-5L) & 0xffffffffL)).U)
    cfg.bitWidth.poke((if (schemeRd) 0 else 4).U)
    cfg.exceptionCount.poke(4.U)
    cfg.sampleCount.poke(1024.U)
    cfg.isValid.poke(true.B)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def runVector(
      dut: AlpFp32VectorPayloadMapRoundTrip,
      schemeRd: Boolean): Unit = {
    configure(dut, schemeRd)
    for (position <- 0 until 1024) {
      val exception = position % 257 == 0
      val signed = position % 11 - 5
      val right = (position * 17L) & ((1L << 23) - 1L)
      val index = if (exception) 2 else position & 1
      val side =
        if (exception && schemeRd) 124L
        else if (exception) 0x7fc00000L + position
        else 0L
      val encoded =
        if (schemeRd || exception) 0L
        else signed.toLong & 0xffffffffL

      dut.io.in.bits.schemeRd.poke(schemeRd.B)
      dut.io.in.bits.encodedBits.poke(encoded.U)
      dut.io.in.bits.rightBits.poke(
        (if (schemeRd) right else 0L).U)
      dut.io.in.bits.dictionaryIndex.poke(
        (if (schemeRd) index else 0).U)
      dut.io.in.bits.needsSide.poke(exception.B)
      dut.io.in.bits.sideBits.poke(side.U)
      dut.io.in.bits.frameStart.poke((position == 0).B)
      dut.io.in.bits.frameEnd.poke((position == 1023).B)
      dut.io.in.bits.isValid.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var waited = 0
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.clock.step()
        waited += 1
        assert(waited < 8)
      }
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.schemeRd.expect(schemeRd.B)
      dut.io.out.bits.encodedBits.expect(encoded.U)
      dut.io.out.bits.rightBits.expect(
        (if (schemeRd) right else 0L).U)
      dut.io.out.bits.dictionaryIndex.expect(
        (if (schemeRd) index else 0).U)
      dut.io.out.bits.needsSide.expect(exception.B)
      dut.io.out.bits.sideBits.expect(side.U)
      dut.io.out.bits.frameStart.expect((position == 0).B)
      dut.io.out.bits.frameEnd.expect((position == 1023).B)
      if (position == 17 || position == 700) {
        dut.clock.step(3)
        dut.io.out.bits.sideBits.expect(side.U)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
    }
  }

  it should "preserve all selected decimal and RD records exactly" in {
    test(new AlpFp32VectorPayloadMapRoundTrip)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      runVector(dut, schemeRd = false)
      runVector(dut, schemeRd = true)
    }
  }
}
