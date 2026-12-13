/*
 * ReMoZ | prediction | Binary32RationalLinearCombinationRne
 *
 * - Input: in (Binary32RationalLinearCombinationRneRequest).
 * - Output: out (Binary32RationalLinearCombinationRneResult).
 */

package modularhwcomp.prediction

import chisel3._
import chisel3.util.{Decoupled, log2Ceil}
import modularhwcomp.quantization.Binary32DivRne

/** One bounded ordered rational binary32 linear-combination request. */
final class Binary32RationalLinearCombinationRneRequest(val maxTerms: Int)
    extends Bundle {
  val nTerms = UInt(math.max(1, log2Ceil(maxTerms + 1)).W)
  val valueBits = Vec(maxTerms, UInt(32.W))
  val coefficientBits = Vec(maxTerms, UInt(32.W))
  val denominatorBits = UInt(32.W)
}

/** One checked rational linear-combination result. */
final class Binary32RationalLinearCombinationRneResult extends Bundle {
  val storedBits = UInt(32.W)
  val isValid = Bool()
  val exceptionFlags = UInt(5.W)
}

/**
  * Generic ordered binary32 numerator followed by true IEEE division.
  *
  * The numerator is evaluated as separately rounded products and left-to-right
  * additions by [[Binary32LinearCombinationRne]]. Its final scale is exactly
  * one. The completed numerator is then divided by denominatorBits using the
  * reusable correctly-rounded [[Binary32DivRne]] service. Keeping division as
  * an explicit operation is important for reference algorithms whose `/ 3`,
  * `/ 40`, or `/ 62` expressions are not equivalent in every case to
  * multiplication by a pre-rounded reciprocal.
  *
  * Active inputs and the denominator must be finite, the denominator must be
  * nonzero, and inactive lanes must be canonical +0. One transaction is
  * internally reserved and its output is stable under arbitrary backpressure.
  */
class Binary32RationalLinearCombinationRne(val maxTerms: Int = 6)
    extends Module {
  require(maxTerms >= 2,
    "rational linear combination requires at least two terms")

  private object State extends ChiselEnum {
    val Idle, SubmitNumerator, WaitNumerator, SubmitDivide, WaitDivide,
        Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new Binary32RationalLinearCombinationRneRequest(maxTerms)))
    val out = Decoupled(new Binary32RationalLinearCombinationRneResult)
  })

  private val numerator = Module(new Binary32LinearCombinationRne(maxTerms))
  private val divide = Module(new Binary32DivRne)
  private val stateReg = RegInit(Idle)
  private val requestReg =
    Reg(new Binary32RationalLinearCombinationRneRequest(maxTerms))
  private val numeratorBitsReg = Reg(UInt(32.W))
  private val numeratorFlagsReg = RegInit(0.U(5.W))
  private val resultReg =
    Reg(new Binary32RationalLinearCombinationRneResult)

  private def finite(word: UInt): Bool = word(30, 23) =/= 255.U
  private def nonzero(word: UInt): Bool = word(30, 0).orR
  private val activeFieldsFinite = VecInit((0 until maxTerms).map { index =>
    index.U >= io.in.bits.nTerms ||
      (finite(io.in.bits.valueBits(index)) &&
        finite(io.in.bits.coefficientBits(index)))
  }).asUInt.andR
  private val inactiveCanonical = VecInit((0 until maxTerms).map { index =>
    index.U < io.in.bits.nTerms ||
      (io.in.bits.valueBits(index) === 0.U &&
        io.in.bits.coefficientBits(index) === 0.U)
  }).asUInt.andR
  private val inputAccepted =
    io.in.bits.nTerms >= 1.U &&
      io.in.bits.nTerms <= maxTerms.U &&
      activeFieldsFinite && inactiveCanonical &&
      finite(io.in.bits.denominatorBits) &&
      nonzero(io.in.bits.denominatorBits)

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  numerator.io.in.valid := stateReg === SubmitNumerator
  numerator.io.in.bits.nTerms := requestReg.nTerms
  numerator.io.in.bits.valueBits := requestReg.valueBits
  numerator.io.in.bits.coefficientBits := requestReg.coefficientBits
  numerator.io.in.bits.finalScaleBits := "h3f800000".U // exactly 1.0f
  numerator.io.out.ready := stateReg === WaitNumerator

  divide.io.in.valid := stateReg === SubmitDivide
  divide.io.in.bits.numeratorBits := numeratorBitsReg
  divide.io.in.bits.denominatorBits := requestReg.denominatorBits
  divide.io.out.ready := stateReg === WaitDivide

  when(io.in.fire) {
    when(inputAccepted) {
      requestReg := io.in.bits
      numeratorFlagsReg := 0.U
      stateReg := SubmitNumerator
    }.otherwise {
      resultReg.storedBits := 0.U
      resultReg.isValid := false.B
      resultReg.exceptionFlags := 0.U
      stateReg := Result
    }
  }

  when(stateReg === SubmitNumerator && numerator.io.in.fire) {
    stateReg := WaitNumerator
  }

  when(stateReg === WaitNumerator && numerator.io.out.fire) {
    when(numerator.io.out.bits.isValid) {
      numeratorBitsReg := numerator.io.out.bits.storedBits
      numeratorFlagsReg := numerator.io.out.bits.exceptionFlags
      stateReg := SubmitDivide
    }.otherwise {
      resultReg.storedBits := 0.U
      resultReg.isValid := false.B
      resultReg.exceptionFlags := numerator.io.out.bits.exceptionFlags
      stateReg := Result
    }
  }

  when(stateReg === SubmitDivide && divide.io.in.fire) {
    stateReg := WaitDivide
  }

  when(stateReg === WaitDivide && divide.io.out.fire) {
    val allFlags = numeratorFlagsReg | divide.io.out.bits.exceptionFlags
    val resultFinite = finite(divide.io.out.bits.storedBits)
    val resultValid = resultFinite && !allFlags(4, 2).orR
    resultReg.storedBits :=
      Mux(resultValid, divide.io.out.bits.storedBits, 0.U)
    resultReg.isValid := resultValid
    resultReg.exceptionFlags := allFlags
    stateReg := Result
  }

  when(stateReg === Result && io.out.fire) {
    stateReg := Idle
  }
}

object EmitBinary32RationalLinearCombination6Rne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32RationalLinearCombinationRne(6),
    Array("--target-dir",
      "build/binary32_rational_linear_combination6_rne"))
}
