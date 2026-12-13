/*
 * ReMoZ | hpez | HpezBinary32InterpolationPredictor
 *
 * - Input: in (HpezBinary32PredictionRequest).
 * - Output: out (HpezBinary32PredictionResult).
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.prediction.Binary32RationalLinearCombinationRne
import modularhwcomp.protocol.StreamStatus

/** HPEZ interpolation formulas retained by the fixed FP32 profile. */
object HpezBinary32InterpolationKind extends ChiselEnum {
  val Linear,
      CopyLeft,
      LinearExtrapolate,
      Lorenzo,
      QuadraticFront,
      QuadraticFrontAdjacent,
      QuadraticBack,
      QuadraticBackAdjacent,
      QuadraticExtrapolate,
      QuadraticExtrapolateAdjacent,
      CubicNotAKnot,
      CubicNatural,
      CubicAdjacentNotAKnot,
      CubicAdjacentNatural,
      CubicAdjacentTailNotAKnot,
      CubicAdjacentTailNatural = Value
}

/** One HPEZ prediction request with operands in increasing coordinate order. */
final class HpezBinary32PredictionRequest extends Bundle {
  val originalBits = UInt(32.W)
  val kind = HpezBinary32InterpolationKind()
  val operandBits = Vec(6, UInt(32.W))
  val frameStart = Bool()
  val frameEnd = Bool()
}

/** One HPEZ prediction result with preserved sample metadata. */
final class HpezBinary32PredictionResult extends Bundle {
  val originalBits = UInt(32.W)
  val predictedBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

private object HpezBinary32InterpolationConstants {
  def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  val Zero: BigInt = bits(0.0F)
  val One: BigInt = bits(1.0F)
  val Two: BigInt = bits(2.0F)
  val Three: BigInt = bits(3.0F)
  val Four: BigInt = bits(4.0F)
  val Six: BigInt = bits(6.0F)
  val Nine: BigInt = bits(9.0F)
  val Eighteen: BigInt = bits(18.0F)
  val TwentyThree: BigInt = bits(23.0F)
  val FortySix: BigInt = bits(46.0F)
  val MinusOne: BigInt = bits(-1.0F)
  val MinusThree: BigInt = bits(-3.0F)
  val MinusEighteen: BigInt = bits(-18.0F)
  val MinusHalf: BigInt = bits(-0.5F)
  val MinusFour: BigInt = bits(-4.0F)
  val MinusTen: BigInt = bits(-10.0F)
  val MinusFifteen: BigInt = bits(-15.0F)
  val MinusSeventyTwo: BigInt = bits(-72.0F)
  val Half: BigInt = bits(0.5F)
  val ThreeHalves: BigInt = bits(1.5F)
  val Eight: BigInt = bits(8.0F)
  val Ten: BigInt = bits(10.0F)
  val Twelve: BigInt = bits(12.0F)
  val Fifteen: BigInt = bits(15.0F)
  val Sixteen: BigInt = bits(16.0F)
  val Twenty: BigInt = bits(20.0F)
  val Forty: BigInt = bits(40.0F)
  val SixtyTwo: BigInt = bits(62.0F)
  val OneHundredEighteen: BigInt = bits(118.0F)
  val OneHundredEightyOne: BigInt = bits(181.0F)
  val TwoHundredTwentyFour: BigInt = bits(224.0F)
}

/**
  * Family-specific HPEZ binary32 interpolation predictor.
  *
  * The wrapper maps HPEZ/QoZ 2.0's linear, Lorenzo, boundary-quadratic,
  * natural/not-a-knot cubic, and adjacent cubic formulas onto the generic
  * ordered six-term linear-combination service. It owns only formula selection
  * and HPEZ operand meaning; all IEEE arithmetic and stall behavior remain in
  * the reusable primitive. Operands are ordered left-to-right in coordinate
  * space, and unused operand lanes must be canonical +0.
  *
  * This predictor is intentionally separate from HPEZ level traversal,
  * autotuning metadata, quantization, Huffman coding, and Zstd framing. That
  * split exposes the generic arithmetic for reuse while keeping the selected
  * HPEZ algorithm profile auditable.
  */
class HpezBinary32InterpolationPredictor extends Module {
  import HpezBinary32InterpolationConstants._
  import HpezBinary32InterpolationKind._

  private object State extends ChiselEnum {
    val Idle, Submit, Wait, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new HpezBinary32PredictionRequest))
    val out = Decoupled(new HpezBinary32PredictionResult)
  })

  private val kernel =
    Module(new Binary32RationalLinearCombinationRne(6))
  private val stateReg = RegInit(Idle)
  private val requestReg = Reg(new HpezBinary32PredictionRequest)
  private val resultReg = Reg(new HpezBinary32PredictionResult)

  private def finite(word: UInt): Bool = word(30, 23) =/= 255.U
  private def requiredOperands(kind: HpezBinary32InterpolationKind.Type): UInt =
    MuxLookup(kind.asUInt, 2.U(3.W), Seq(
      CopyLeft.asUInt -> 1.U,
      QuadraticFront.asUInt -> 3.U,
      QuadraticFrontAdjacent.asUInt -> 3.U,
      QuadraticBack.asUInt -> 3.U,
      QuadraticBackAdjacent.asUInt -> 3.U,
      QuadraticExtrapolate.asUInt -> 3.U,
      QuadraticExtrapolateAdjacent.asUInt -> 3.U,
      CubicNotAKnot.asUInt -> 4.U,
      CubicNatural.asUInt -> 4.U,
      CubicAdjacentNotAKnot.asUInt -> 6.U,
      CubicAdjacentNatural.asUInt -> 6.U,
      CubicAdjacentTailNotAKnot.asUInt -> 5.U,
      CubicAdjacentTailNatural.asUInt -> 5.U))

  private val inputTerms = requiredOperands(io.in.bits.kind)
  private val activeFinite = VecInit((0 until 6).map { index =>
    index.U >= inputTerms || finite(io.in.bits.operandBits(index))
  }).asUInt.andR
  private val inactiveCanonical = VecInit((0 until 6).map { index =>
    index.U < inputTerms || io.in.bits.operandBits(index) === 0.U
  }).asUInt.andR
  private val inputAccepted =
    finite(io.in.bits.originalBits) && activeFinite && inactiveCanonical

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private val kernelTerms = WireDefault(requiredOperands(requestReg.kind))
  private val kernelDenominator = WireDefault(One.U(32.W))
  private val kernelValues = Wire(Vec(6, UInt(32.W)))
  private val kernelCoefficients = Wire(Vec(6, UInt(32.W)))
  (0 until 6).foreach { index =>
    kernelValues(index) := requestReg.operandBits(index)
    kernelCoefficients(index) := Zero.U
  }

  switch(requestReg.kind) {
    is(Linear) {
      kernelCoefficients(0) := One.U
      kernelCoefficients(1) := One.U
      kernelDenominator := Two.U
    }
    is(CopyLeft) {
      kernelCoefficients(0) := One.U
    }
    is(LinearExtrapolate) {
      kernelCoefficients(0) := MinusHalf.U
      kernelCoefficients(1) := ThreeHalves.U
    }
    is(Lorenzo) {
      // Preserve the upstream source order `2*b-a`.
      kernelValues(0) := requestReg.operandBits(1)
      kernelValues(1) := requestReg.operandBits(0)
      kernelCoefficients(0) := Two.U
      kernelCoefficients(1) := MinusOne.U
    }
    is(QuadraticFront) {
      kernelCoefficients(0) := Three.U
      kernelCoefficients(1) := Six.U
      kernelCoefficients(2) := MinusOne.U
      kernelDenominator := Eight.U
    }
    is(QuadraticFrontAdjacent) {
      kernelCoefficients(0) := One.U
      kernelCoefficients(1) := Three.U
      kernelCoefficients(2) := MinusOne.U
      kernelDenominator := Three.U
    }
    is(QuadraticBack) {
      kernelCoefficients(0) := MinusOne.U
      kernelCoefficients(1) := Six.U
      kernelCoefficients(2) := Three.U
      kernelDenominator := Eight.U
    }
    is(QuadraticBackAdjacent) {
      kernelCoefficients(0) := MinusOne.U
      kernelCoefficients(1) := Three.U
      kernelCoefficients(2) := One.U
      kernelDenominator := Three.U
    }
    is(QuadraticExtrapolate) {
      kernelCoefficients(0) := Three.U
      kernelCoefficients(1) := MinusTen.U
      kernelCoefficients(2) := Fifteen.U
      kernelDenominator := Eight.U
    }
    is(QuadraticExtrapolateAdjacent) {
      kernelCoefficients(0) := One.U
      kernelCoefficients(1) := MinusThree.U
      kernelCoefficients(2) := Three.U
    }
    is(CubicNotAKnot) {
      kernelCoefficients(0) := MinusOne.U
      kernelCoefficients(1) := Nine.U
      kernelCoefficients(2) := Nine.U
      kernelCoefficients(3) := MinusOne.U
      kernelDenominator := Sixteen.U
    }
    is(CubicNatural) {
      kernelCoefficients(0) := MinusThree.U
      kernelCoefficients(1) := TwentyThree.U
      kernelCoefficients(2) := TwentyThree.U
      kernelCoefficients(3) := MinusThree.U
      kernelDenominator := Forty.U
    }
    is(CubicAdjacentNotAKnot) {
      kernelTerms := 4.U
      kernelValues(0) := requestReg.operandBits(1)
      kernelValues(1) := requestReg.operandBits(2)
      kernelValues(2) := requestReg.operandBits(3)
      kernelValues(3) := requestReg.operandBits(4)
      kernelValues(4) := 0.U
      kernelValues(5) := 0.U
      kernelCoefficients(0) := MinusOne.U
      kernelCoefficients(1) := Four.U
      kernelCoefficients(2) := Four.U
      kernelCoefficients(3) := MinusOne.U
      kernelDenominator := Six.U
    }
    is(CubicAdjacentNatural) {
      kernelCoefficients(0) := Three.U
      kernelCoefficients(1) := MinusEighteen.U
      kernelCoefficients(2) := FortySix.U
      kernelCoefficients(3) := FortySix.U
      kernelCoefficients(4) := MinusEighteen.U
      kernelCoefficients(5) := Three.U
      kernelDenominator := SixtyTwo.U
    }
    is(CubicAdjacentTailNotAKnot) {
      kernelTerms := 4.U
      kernelValues(0) := requestReg.operandBits(1)
      kernelValues(1) := requestReg.operandBits(2)
      kernelValues(2) := requestReg.operandBits(3)
      kernelValues(3) := requestReg.operandBits(4)
      kernelValues(4) := 0.U
      kernelValues(5) := 0.U
      kernelCoefficients(0) := MinusFour.U
      kernelCoefficients(1) := Fifteen.U
      kernelCoefficients(2) := Ten.U
      kernelCoefficients(3) := MinusOne.U
      kernelDenominator := Twenty.U
    }
    is(CubicAdjacentTailNatural) {
      kernelTerms := 5.U
      kernelCoefficients(0) := Twelve.U
      kernelCoefficients(1) := MinusSeventyTwo.U
      kernelCoefficients(2) := OneHundredEightyOne.U
      kernelCoefficients(3) := OneHundredEighteen.U
      kernelCoefficients(4) := MinusFifteen.U
      kernelDenominator := TwoHundredTwentyFour.U
    }
  }

  kernel.io.in.valid := stateReg === Submit
  kernel.io.in.bits.nTerms := kernelTerms
  kernel.io.in.bits.valueBits := kernelValues
  kernel.io.in.bits.coefficientBits := kernelCoefficients
  kernel.io.in.bits.denominatorBits := kernelDenominator
  kernel.io.out.ready := stateReg === Wait

  when(io.in.fire) {
    when(inputAccepted) {
      requestReg := io.in.bits
      stateReg := Submit
    }.otherwise {
      resultReg.originalBits := 0.U
      resultReg.predictedBits := 0.U
      resultReg.arithmeticExceptionFlags := 0.U
      resultReg.isValid := false.B
      resultReg.status := StreamStatus.ProtocolViolation
      resultReg.frameStart := false.B
      resultReg.frameEnd := false.B
      stateReg := Result
    }
  }

  when(stateReg === Submit && kernel.io.in.fire) {
    stateReg := Wait
  }

  when(stateReg === Wait && kernel.io.out.fire) {
    resultReg.originalBits :=
      Mux(kernel.io.out.bits.isValid, requestReg.originalBits, 0.U)
    resultReg.predictedBits := kernel.io.out.bits.storedBits
    resultReg.arithmeticExceptionFlags :=
      kernel.io.out.bits.exceptionFlags
    resultReg.isValid := kernel.io.out.bits.isValid
    resultReg.status := Mux(
      kernel.io.out.bits.isValid,
      StreamStatus.Success,
      StreamStatus.ArithmeticOverflow)
    resultReg.frameStart :=
      Mux(kernel.io.out.bits.isValid, requestReg.frameStart, false.B)
    resultReg.frameEnd :=
      Mux(kernel.io.out.bits.isValid, requestReg.frameEnd, false.B)
    stateReg := Result
  }

  when(stateReg === Result && io.out.fire) {
    stateReg := Idle
  }
}

object EmitHpezBinary32InterpolationPredictor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezBinary32InterpolationPredictor,
    Array("--target-dir", "build/hpez_binary32_interpolation_predictor"))
}
