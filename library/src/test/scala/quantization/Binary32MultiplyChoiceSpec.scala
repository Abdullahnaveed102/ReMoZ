/*
 * ReMoZ | quantization | Binary32MultiplyChoiceSpec
 *
 * - Retain the underflow distinction through a weighted-interpolation result.
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.prediction._
import org.scalatest.flatspec.AnyFlatSpec

/** Drive real consumer ports. The wrapper only supplies fixed test weights. */
private class MultiplyConsumerProbe(kind: String, choice: Binary32MultiplyChoice) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Bundle {
      val word = UInt(32.W); val integer = UInt(64.W); val reject = Bool()
    }))
    val out = Decoupled(new Bundle {
      val a = UInt(32.W); val b = UInt(32.W); val ok = Bool(); val flags = UInt(5.W)
    })
  })
  val word = io.in.bits.word; val one = "h3f800000".U(32.W)
  val weight = Mux(io.in.bits.reject, "h7fc00000".U(32.W), one)
  def link[A <: Data,B <: Data](a: DecoupledIO[A], b: DecoupledIO[B]): Unit = {
    a.valid := io.in.valid; io.in.ready := a.ready
    io.out.valid := b.valid; b.ready := io.out.ready
  }
  io.out.bits.b := 0.U
  kind match {
    case "dequantize" =>
      val m = Module(new Binary32LinearDequantizerRne(choice)); link(m.io.in,m.io.out)
      m.io.in.bits.indexBits := io.in.bits.integer; m.io.in.bits.quantumBits := weight
      io.out.bits.a := m.io.out.bits.coefficientBits; io.out.bits.ok := m.io.out.bits.isValid; io.out.bits.flags := m.io.out.bits.exceptionFlags
    case "row" =>
      val m = Module(new Binary32TridiagonalRowApplyRne(choice)); link(m.io.in,m.io.out)
      m.io.in.bits.lowerValueBits := word; m.io.in.bits.centerValueBits := word; m.io.in.bits.upperValueBits := word
      m.io.in.bits.lowerCoefficientBits := one; m.io.in.bits.diagonalCoefficientBits := weight; m.io.in.bits.upperCoefficientBits := one
      m.io.in.bits.hasLower := true.B; m.io.in.bits.hasUpper := true.B
      io.out.bits.a := m.io.out.bits.storedBits; io.out.bits.ok := m.io.out.bits.isValid; io.out.bits.flags := m.io.out.bits.exceptionFlags
    case "restriction" =>
      val m = Module(new Binary32RestrictionPairAddRne(choice)); link(m.io.in,m.io.out)
      m.io.in.bits.middleBits := word; m.io.in.bits.leftAccumulatorBits := word; m.io.in.bits.rightAccumulatorBits := 0.U
      m.io.in.bits.leftWeightBits := one; m.io.in.bits.rightWeightBits := one; m.io.in.bits.reciprocalWidthBits := weight
      io.out.bits.a := m.io.out.bits.leftBits; io.out.bits.b := m.io.out.bits.rightBits; io.out.bits.ok := m.io.out.bits.isValid; io.out.bits.flags := m.io.out.bits.exceptionFlags
    case "interpolate" =>
      val m = Module(new Binary32WeightedInterpolationAddRne(choice)); link(m.io.in,m.io.out)
      m.io.in.bits.targetBits := word; m.io.in.bits.leftBits := word; m.io.in.bits.rightBits := word
      m.io.in.bits.leftWeightBits := one; m.io.in.bits.rightWeightBits := one; m.io.in.bits.reciprocalWidthBits := weight
      io.out.bits.a := m.io.out.bits.storedBits; io.out.bits.ok := m.io.out.bits.isValid; io.out.bits.flags := m.io.out.bits.exceptionFlags
  }
}
class Binary32MultiplyChoiceSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Elaboration-time binary32 multiplier choices"
  it should "retain the underflow distinction through a weighted-interpolation result" in {
    for (choice <- Seq(Binary32MultiplyChoice.Iterative,Binary32MultiplyChoice.Pipelined)) {
      test(new Binary32WeightedInterpolationAddRne(choice)) { d =>
        d.io.in.valid.poke(false.B); d.io.out.ready.poke(false.B); d.clock.step()
        for ((lhs,weight,flags) <- Seq((0x00800000L,0x3f7fffffL,3),(0x007fffffL,0x3f800001L,1),(0x00800000L,0x3f800000L,0))) {
          d.io.in.bits.targetBits.poke(0.U); d.io.in.bits.leftBits.poke(lhs.U); d.io.in.bits.rightBits.poke(0.U)
          d.io.in.bits.leftWeightBits.poke(weight.U); d.io.in.bits.rightWeightBits.poke(0.U)
          d.io.in.bits.reciprocalWidthBits.poke("h3f800000".U); d.io.in.valid.poke(true.B)
          d.io.in.ready.expect(true.B); d.clock.step(); d.io.in.valid.poke(false.B)
          var t=0; while (!d.io.out.valid.peek().litToBoolean && t<700) { d.clock.step(); t+=1 }; assert(t<700)
          for (_ <- 0 until 4) {
            d.io.out.valid.expect(true.B); d.io.out.bits.isValid.expect(true.B)
            d.io.out.bits.storedBits.expect("h00800000".U); d.io.out.bits.exceptionFlags.expect(flags.U); d.clock.step()
          }
          d.io.out.ready.poke(true.B); d.clock.step(); d.io.out.ready.poke(false.B)
        }
      }
    }
  }
  for (kind <- Seq("dequantize","row","restriction","interpolate")) {
    it should s"preserve $kind values, refusal, flags, and held results with either public multiplier" in {
      def bits(n: Int) = BigInt(java.lang.Float.floatToRawIntBits(n.toFloat).toLong & 0xffffffffL)
      def inspect(choice: Binary32MultiplyChoice) = {
        var latencies = Vector.empty[Int]
        var responses = Vector.empty[(BigInt,BigInt,Boolean,BigInt)]
        test(new MultiplyConsumerProbe(kind,choice)) { d =>
          d.io.in.valid.poke(false.B); d.io.out.ready.poke(false.B); d.clock.step()
          for ((n,invalid) <- Seq((2,false),(1,true),(-3,false),(17,false))) {
            d.io.in.bits.word.poke(bits(n).U); d.io.in.bits.integer.poke((BigInt(n) & ((BigInt(1)<<64)-1)).U)
            d.io.in.bits.reject.poke(invalid.B); d.io.in.valid.poke(true.B)
            d.io.in.ready.expect(true.B); d.clock.step(); d.io.in.valid.poke(false.B)
            var waited=0
            while (!d.io.out.valid.peek().litToBoolean && waited<700) { d.clock.step(); waited+=1 }
            assert(waited<700)
            def data = (d.io.out.bits.a.peek().litValue,d.io.out.bits.b.peek().litValue,d.io.out.bits.ok.peek().litToBoolean,d.io.out.bits.flags.peek().litValue)
            val result=data; assert(result._3 == !invalid)
            if (!invalid) {
              val expected=kind match { case "dequantize" => (n,0); case "restriction" => (2*n,n); case _ => (3*n,0) }
              assert(result._1==bits(expected._1) && result._2==bits(expected._2) && result._4==0)
            }
            for (_ <- 0 until 5) { d.io.out.valid.expect(true.B); assert(data==result); d.clock.step() }
            d.io.out.ready.poke(true.B); d.clock.step(); d.io.out.ready.poke(false.B)
            responses :+= result; latencies :+= waited
          }
        }
        (responses,latencies)
      }
      val old=inspect(Binary32MultiplyChoice.Iterative); val pipe=inspect(Binary32MultiplyChoice.Pipelined)
      assert(old._1==pipe._1)
      for (i <- Seq(0,2,3)) assert(pipe._2(i)<old._2(i))
    }
  }
}
