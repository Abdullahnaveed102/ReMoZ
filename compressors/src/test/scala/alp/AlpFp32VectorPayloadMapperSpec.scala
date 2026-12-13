/*
 * ReMoZ | alp | AlpFp32VectorPayloadMapperSpec
 *
 * - Map decimal and RD vectors to exact reciprocal payload fields.
 */

package modularhwcomp.families.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32VectorPayloadMapperSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "AlpFp32VectorPayloadMapper"

  private def baseDescriptor(
      dut: AlpFp32VectorPayloadMapper,
      schemeRd: Boolean,
      exceptionCount: Int
  ): Unit = {
    dut.io.cfg.bits.schemeRd.poke(schemeRd.B)
    dut.io.cfg.bits.exceptionCount.poke(exceptionCount.U)
    dut.io.cfg.bits.sampleCount.poke(1024.U)
    dut.io.cfg.bits.isValid.poke(true.B)
  }

  private def configureDecimal(
      dut: AlpFp32VectorPayloadMapper): Unit = {
    baseDescriptor(dut, schemeRd = false, exceptionCount = 4)
    dut.io.cfg.bits.factor.poke(7.U)
    dut.io.cfg.bits.exponent.poke(8.U)
    dut.io.cfg.bits.rightBitWidth.poke(0.U)
    dut.io.cfg.bits.leftBitWidth.poke(0.U)
    dut.io.cfg.bits.dictionarySize.poke(0.U)
    for (index <- 0 until 8) {
      dut.io.cfg.bits.dictionary(index).poke(0.U)
    }
    dut.io.cfg.bits.replacementBits.poke(
      ((-4L) & 0xffffffffL).U)
    dut.io.cfg.bits.baseBits.poke(
      ((-5L) & 0xffffffffL).U)
    dut.io.cfg.bits.bitWidth.poke(4.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def configureRd(
      dut: AlpFp32VectorPayloadMapper,
      duplicateDictionary: Boolean = false): Unit = {
    baseDescriptor(dut, schemeRd = true, exceptionCount = 4)
    dut.io.cfg.bits.factor.poke(0.U)
    dut.io.cfg.bits.exponent.poke(0.U)
    dut.io.cfg.bits.rightBitWidth.poke(23.U)
    dut.io.cfg.bits.leftBitWidth.poke(1.U)
    dut.io.cfg.bits.dictionarySize.poke(2.U)
    for (index <- 0 until 8) {
      val value =
        if (index == 0) 126
        else if (index == 1) {
          if (duplicateDictionary) 126 else 125
        } else 0
      dut.io.cfg.bits.dictionary(index).poke(value.U)
    }
    dut.io.cfg.bits.replacementBits.poke(0.U)
    dut.io.cfg.bits.baseBits.poke(0.U)
    dut.io.cfg.bits.bitWidth.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def acceptAtom(
      dut: AlpFp32VectorPayloadMapper,
      position: Int
  )(check: => Unit): Unit = {
    dut.io.out.valid.expect(true.B)
    check
    if (position == 17 || position == 700) {
      val heldPrimary = dut.io.out.bits.primaryBits.peek().litValue
      val heldSide = dut.io.out.bits.sideBits.peek().litValue
      dut.clock.step(3)
      dut.io.out.bits.primaryBits.expect(heldPrimary.U)
      dut.io.out.bits.sideBits.expect(heldSide.U)
    }
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
  }

  it should "map decimal and RD vectors to exact reciprocal payload fields" in {
    test(new AlpFp32VectorPayloadMapper)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      configureDecimal(dut)
      for (position <- 0 until 1024) {
        val exception = position % 257 == 0
        val signed = position % 11 - 5
        val encoded = signed.toLong & 0xffffffffL
        dut.io.in.bits.schemeRd.poke(false.B)
        dut.io.in.bits.encodedBits.poke(
          (if (exception) 0L else encoded).U)
        dut.io.in.bits.rightBits.poke(0.U)
        dut.io.in.bits.dictionaryIndex.poke(0.U)
        dut.io.in.bits.needsSide.poke(exception.B)
        dut.io.in.bits.sideBits.poke(
          (if (exception) 0x7fc00000L + position else 0L).U)
        dut.io.in.bits.frameStart.poke((position == 0).B)
        dut.io.in.bits.frameEnd.poke((position == 1023).B)
        dut.io.in.bits.isValid.poke(true.B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        val normalized = if (exception) -4 else signed
        acceptAtom(dut, position) {
          dut.io.out.bits.isValid.expect(true.B)
          dut.io.out.bits.schemeRd.expect(false.B)
          dut.io.out.bits.primaryBits.expect((normalized + 5).U)
          dut.io.out.bits.primaryWidth.expect(4.U)
          dut.io.out.bits.secondaryBits.expect(0.U)
          dut.io.out.bits.secondaryWidth.expect(0.U)
          dut.io.out.bits.needsSide.expect(exception.B)
          dut.io.out.bits.sidePosition.expect(position.U)
          dut.io.out.bits.sideWidth.expect(
            (if (exception) 32 else 0).U)
          dut.io.out.bits.frameStart.expect((position == 0).B)
          dut.io.out.bits.frameEnd.expect((position == 1023).B)
        }
      }

      configureRd(dut)
      for (position <- 0 until 1024) {
        val exception = position % 257 == 0
        val right = (position * 17L) & ((1L << 23) - 1L)
        val index = if (exception) 2 else position & 1
        dut.io.in.bits.schemeRd.poke(true.B)
        dut.io.in.bits.encodedBits.poke(0.U)
        dut.io.in.bits.rightBits.poke(right.U)
        dut.io.in.bits.dictionaryIndex.poke(index.U)
        dut.io.in.bits.needsSide.poke(exception.B)
        dut.io.in.bits.sideBits.poke(
          (if (exception) 124L else 0L).U)
        dut.io.in.bits.frameStart.poke((position == 0).B)
        dut.io.in.bits.frameEnd.poke((position == 1023).B)
        dut.io.in.bits.isValid.poke(true.B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        acceptAtom(dut, position) {
          dut.io.out.bits.isValid.expect(true.B)
          dut.io.out.bits.schemeRd.expect(true.B)
          dut.io.out.bits.primaryBits.expect(right.U)
          dut.io.out.bits.primaryWidth.expect(23.U)
          dut.io.out.bits.secondaryBits.expect(
            (index & 1).U)
          dut.io.out.bits.secondaryWidth.expect(1.U)
          dut.io.out.bits.needsSide.expect(exception.B)
          dut.io.out.bits.sidePosition.expect(position.U)
          dut.io.out.bits.sideBits.expect(
            (if (exception) 124L else 0L).U)
          dut.io.out.bits.sideWidth.expect(
            (if (exception) 9 else 0).U)
        }
      }

      // Duplicate active dictionary entries violate the strict descriptor.
      configureRd(dut, duplicateDictionary = true)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.out.bits.primaryBits.expect(0.U)
      dut.io.out.bits.sideBits.expect(0.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
