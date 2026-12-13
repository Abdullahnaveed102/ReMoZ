/*
 * ReMoZ | quantization | Binary32ExactScaleSpec
 *
 * - Preserve words and IEEE flags for exact normal scales and every fallback class.
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable.ArrayBuffer

/** Compare stored words and exception flags, including the cases that must
  * keep using the generic datapath. Java arithmetic is an independent word
  * check for finite operands; HardFloat supplies the separate flag reference.
  */
class Binary32ExactScaleSpec extends AnyFlatSpec with ChiselScalatestTester {
  private type Operand = (Long, Long)
  private type Observed = (Long, Int)
  private def bits(exp: Int, frac: Int, sign: Boolean): Long =
    (if (sign) 0x80000000L else 0L) | (exp.toLong << 23) | frac.toLong
  private def eligible(a: Long, b: Long): Boolean = {
    val x=(a>>>23 & 255).toInt; val y=(b>>>23 & 255).toInt
    x>0 && x<255 && y>0 && y<255 && x+y>=128 && x+y<=381 &&
      ((a & 0x7fffffL)==0L || (b & 0x7fffffL)==0L)
  }
  private val directed = Vector[Operand](
    (0x7f800000L,0L),(0xff800000L,0x3f800000L),(0x7f812345L,0x40000000L),
    (0x7fc12345L,0x40000000L),(0L,0xc0000000L),(0x80000000L,0x3f800000L),
    (1L,0x3f000000L),(3L,0x3f000000L),(0x007fffffL,0x40000000L),
    (0x00800000L,0x3f000000L),(0x7f7fffffL,0x40000000L),
    (0x3f800001L,0x3f800001L),(0x80800001L,0x3f000000L))
  // Exercise each crossover from both sides, both exponent orderings, and
  // signs and fractions that a power-of-two-only dataset would not exercise.
  private val inputs = directed ++ (for {
    sum <- Vector(126,127,128,129,254,255,256,379,380,381,382,383)
    x <- Vector(1,63,126,127,128,192,253,254) if sum-x >= 1 && sum-x <= 254
    flip <- Vector(false,true)
  } yield {
    val a=bits(x,0,x%2==0); val b=bits(sum-x,if(sum%2==0) 0x7fffff else 0x400001,flip)
    if(flip) (b,a) else (a,b)
  })
  private def runCase(in: DecoupledIO[Binary32MulRneRequest], out: DecoupledIO[Binary32MulRneResult],
                      clock: Clock, a: Long, b: Long): (Observed,Int) = {
    in.ready.expect(true.B); out.ready.poke(false.B); in.valid.poke(true.B)
    in.bits.lhsBits.poke(a.U); in.bits.rhsBits.poke(b.U); clock.step(); in.valid.poke(false.B)
    var wait=0
    while (!out.valid.peek().litToBoolean && wait<40) {clock.step();wait+=1}
    assert(wait<40)
    val r=(out.bits.storedBits.peek().litValue.toLong,out.bits.exceptionFlags.peek().litValue.toInt)
    for(_ <- 0 until 3) {
      out.valid.expect(true.B); out.bits.storedBits.expect(r._1.U); out.bits.exceptionFlags.expect(r._2.U)
      clock.step()
    }
    out.ready.poke(true.B); clock.step()
    (r,wait)
  }
  it should "preserve words and IEEE flags for exact normal scales and every fallback class" in {
    val refs=ArrayBuffer.empty[Observed]
    test(new Binary32MulRne) { dut =>
      dut.io.in.valid.poke(false.B);dut.io.out.ready.poke(false.B);dut.clock.step()
      inputs.foreach {case (a,b)=>refs+=runCase(dut.io.in,dut.io.out,dut.clock,a,b)._1}
    }
    for(shortcut <- Seq(false,true)) test(new Binary32MulRneIterative(shortcut)) { dut =>
      dut.io.in.valid.poke(false.B);dut.io.out.ready.poke(false.B);dut.clock.step()
      var fast=0
      inputs.zip(refs).foreach {case ((a,b),reference) =>
        val (wordFlags,delay)=runCase(dut.io.in,dut.io.out,dut.clock,a,b)
        assert(wordFlags==reference,f"operands 0x$a%08x 0x$b%08x: $wordFlags != $reference")
        if ((a>>>23 & 255)!=255 && (b>>>23 & 255)!=255) {
          val javaWord=java.lang.Float.floatToRawIntBits(java.lang.Float.intBitsToFloat(a.toInt) *
                            java.lang.Float.intBitsToFloat(b.toInt)).toLong & 0xffffffffL
          assert(wordFlags._1==javaWord)
        }
        if (eligible(a,b)) {
          assert(wordFlags._2==0 && (if(shortcut) delay==1 else delay>24))
          fast+=1
        }
      }
      assert(fast>0 && fast<inputs.size)
      println(s"EXACT_SCALE_PASS shortcut=$shortcut vectors=${inputs.size} eligible=$fast")
    }
  }
}
