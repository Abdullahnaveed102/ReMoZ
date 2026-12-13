/*
 * ReMoZ | alp | AlpFp32VectorAnalyzerSpec
 *
 * - Derive exact decimal FOR and ALP-RD exception metadata.
 */

package modularhwcomp.families.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32VectorAnalyzerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "AlpFp32VectorAnalyzer"

  private def configure(
      dut: AlpFp32VectorAnalyzer,
      schemeRd: Boolean,
      factor: Int = 0,
      exponent: Int = 0,
      rightWidth: Int = 0,
      leftWidth: Int = 0,
      dictionary: Vector[Int] = Vector.empty
  ): Unit = {
    dut.io.cfg.bits.schemeRd.poke(schemeRd.B)
    dut.io.cfg.bits.factor.poke(factor.U)
    dut.io.cfg.bits.exponent.poke(exponent.U)
    dut.io.cfg.bits.rightBitWidth.poke(rightWidth.U)
    dut.io.cfg.bits.leftBitWidth.poke(leftWidth.U)
    dut.io.cfg.bits.dictionarySize.poke(dictionary.size.U)
    dut.io.cfg.bits.sampledValues.poke(32.U)
    dut.io.cfg.bits.isValid.poke(true.B)
    for (index <- 0 until 8) {
      dut.io.cfg.bits.dictionary(index).poke(
        dictionary.lift(index).getOrElse(0).U)
    }
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def send(
      dut: AlpFp32VectorAnalyzer,
      position: Int,
      schemeRd: Boolean,
      encoded: Long = 0L,
      right: Long = 0L,
      index: Int = 0,
      needsSide: Boolean = false,
      side: Long = 0L
  ): Unit = {
    dut.io.in.bits.schemeRd.poke(schemeRd.B)
    dut.io.in.bits.encodedBits.poke(encoded.U)
    dut.io.in.bits.rightBits.poke(right.U)
    dut.io.in.bits.dictionaryIndex.poke(index.U)
    dut.io.in.bits.needsSide.poke(needsSide.B)
    dut.io.in.bits.sideBits.poke(side.U)
    dut.io.in.bits.frameStart.poke((position == 0).B)
    dut.io.in.bits.frameEnd.poke((position == 1023).B)
    dut.io.in.bits.isValid.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def consumeDescriptor(
      dut: AlpFp32VectorAnalyzer
  )(check: => Unit): Unit = {
    var waited = 0
    while (!dut.io.out.valid.peek().litToBoolean) {
      dut.clock.step()
      waited += 1
      assert(waited < 20)
    }
    check
    val held = Vector(
      dut.io.out.bits.schemeRd.peek().litValue,
      dut.io.out.bits.baseBits.peek().litValue,
      dut.io.out.bits.bitWidth.peek().litValue,
      dut.io.out.bits.exceptionCount.peek().litValue,
      dut.io.out.bits.isValid.peek().litValue)
    dut.clock.step(4)
    Vector(
      dut.io.out.bits.schemeRd.peek().litValue,
      dut.io.out.bits.baseBits.peek().litValue,
      dut.io.out.bits.bitWidth.peek().litValue,
      dut.io.out.bits.exceptionCount.peek().litValue,
      dut.io.out.bits.isValid.peek().litValue) shouldBe held
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
  }

  it should "derive exact decimal FOR and ALP-RD exception metadata" in {
    test(new AlpFp32VectorAnalyzer)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      configure(
        dut,
        schemeRd = false,
        factor = 7,
        exponent = 8)
      var firstOrdinary = 0L
      var exceptions = 0
      for (position <- 0 until 1024) {
        val exception = position % 100 == 0
        val signed = position % 101 - 50
        val encoded = signed.toLong & 0xffffffffL
        if (exception) {
          exceptions += 1
        } else if (firstOrdinary == 0L) {
          firstOrdinary = encoded
        }
        send(
          dut,
          position,
          schemeRd = false,
          encoded = if (exception) 0L else encoded,
          needsSide = exception,
          side = if (exception) 0x7fc00000L + position else 0L)
      }
      consumeDescriptor(dut) {
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.schemeRd.expect(false.B)
        dut.io.out.bits.factor.expect(7.U)
        dut.io.out.bits.exponent.expect(8.U)
        dut.io.out.bits.replacementBits.expect(firstOrdinary.U)
        dut.io.out.bits.baseBits.expect(((-50L) & 0xffffffffL).U)
        dut.io.out.bits.bitWidth.expect(7.U)
        dut.io.out.bits.exceptionCount.expect(exceptions.U)
        dut.io.out.bits.sampleCount.expect(1024.U)
      }

      configure(
        dut,
        schemeRd = true,
        rightWidth = 23,
        leftWidth = 1,
        dictionary = Vector(126, 125))
      var rdExceptions = 0
      for (position <- 0 until 1024) {
        val exception = position % 257 == 0
        if (exception) rdExceptions += 1
        send(
          dut,
          position,
          schemeRd = true,
          right = (position * 17L) & ((1L << 23) - 1L),
          index = if (exception) 2 else position & 1,
          needsSide = exception,
          side = if (exception) 124L else 0L)
      }
      consumeDescriptor(dut) {
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.schemeRd.expect(true.B)
        dut.io.out.bits.factor.expect(0.U)
        dut.io.out.bits.exponent.expect(0.U)
        dut.io.out.bits.rightBitWidth.expect(23.U)
        dut.io.out.bits.leftBitWidth.expect(1.U)
        dut.io.out.bits.dictionarySize.expect(2.U)
        dut.io.out.bits.dictionary(0).expect(126.U)
        dut.io.out.bits.dictionary(1).expect(125.U)
        dut.io.out.bits.replacementBits.expect(0.U)
        dut.io.out.bits.baseBits.expect(0.U)
        dut.io.out.bits.bitWidth.expect(0.U)
        dut.io.out.bits.exceptionCount.expect(rdExceptions.U)
        dut.io.out.bits.sampleCount.expect(1024.U)
      }
    }
  }
}
