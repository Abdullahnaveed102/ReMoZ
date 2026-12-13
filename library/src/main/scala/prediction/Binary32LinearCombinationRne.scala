/*
 * ReMoZ | prediction | Binary32LinearCombinationRne
 *
 * - Input: in (Binary32LinearCombinationRneRequest).
 * - Output: out (Binary32LinearCombinationRneResult).
 */

package modularhwcomp.prediction

import chisel3._
import chisel3.util.{Decoupled, log2Ceil}
import modularhwcomp.quantization.{
  Binary32AddSubRneIterative,
  Binary32MulRneIterative
}

/** One bounded ordered binary32 linear-combination request. */
final class Binary32LinearCombinationRneRequest(val maxTerms: Int)
    extends Bundle {
  val nTerms = UInt(math.max(1, log2Ceil(maxTerms + 1)).W)
  val valueBits = Vec(maxTerms, UInt(32.W))
  val coefficientBits = Vec(maxTerms, UInt(32.W))
  val finalScaleBits = UInt(32.W)
}

/** One checked, separately rounded binary32 linear-combination result. */
final class Binary32LinearCombinationRneResult extends Bundle {
  val storedBits = UInt(32.W)
  val isValid = Bool()
  val exceptionFlags = UInt(5.W)
}

/**
  * Generic bounded binary32 linear-combination service.
  *
  * For active terms from zero until nTerms, the module evaluates each
  * value times coefficient, accumulates products from the lowest index to the
  * highest index, then multiplies the accumulated sum by finalScaleBits.
  * Every multiply and add has an explicit IEEE binary32 nearest-even rounding
  * point; no FMA contraction or reassociation is permitted. This operation
  * order represents interpolation kernels such as HPEZ natural/not-a-knot
  * cubic prediction without embedding HPEZ traversal or format semantics.
  *
  * All active values, coefficients, and the final scale must be finite.
  * Inactive lanes must be canonical +0. One request is internally reserved and
  * the complete result remains stable under arbitrary output backpressure.
  */
class Binary32LinearCombinationRne(val maxTerms: Int = 6) extends Module {
  require(maxTerms >= 2, "linear combination requires at least two terms")

  private object State extends ChiselEnum {
    val Idle, LaunchMultiply, WaitMultiply, LaunchAdd, WaitAdd,
        LaunchScale, WaitScale, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new Binary32LinearCombinationRneRequest(maxTerms)))
    val out = Decoupled(new Binary32LinearCombinationRneResult)
  })

  private val multiply = Module(new Binary32MulRneIterative)
  private val add = Module(new Binary32AddSubRneIterative)
  private val stateReg = RegInit(Idle)
  private val requestReg =
    Reg(new Binary32LinearCombinationRneRequest(maxTerms))
  private val termIndexReg =
    RegInit(0.U(math.max(1, log2Ceil(maxTerms)).W))
  private val accumulatorReg = Reg(UInt(32.W))
  private val productReg = Reg(UInt(32.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val resultReg = Reg(new Binary32LinearCombinationRneResult)

  private def finite(word: UInt): Bool = word(30, 23) =/= 255.U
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
      activeFieldsFinite &&
      inactiveCanonical &&
      finite(io.in.bits.finalScaleBits)

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  multiply.io.in.valid := false.B
  multiply.io.in.bits.lhsBits := 0.U
  multiply.io.in.bits.rhsBits := 0.U
  multiply.io.out.ready := false.B
  add.io.in.valid := false.B
  add.io.in.bits.lhsBits := 0.U
  add.io.in.bits.rhsBits := 0.U
  add.io.in.bits.subtract := false.B
  add.io.out.ready := false.B

  when(io.in.fire) {
    when(inputAccepted) {
      requestReg := io.in.bits
      termIndexReg := 0.U
      flagsReg := 0.U
      stateReg := LaunchMultiply
    }.otherwise {
      resultReg.storedBits := 0.U
      resultReg.isValid := false.B
      resultReg.exceptionFlags := 0.U
      stateReg := Result
    }
  }

  when(stateReg === LaunchMultiply) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := requestReg.valueBits(termIndexReg)
    multiply.io.in.bits.rhsBits :=
      requestReg.coefficientBits(termIndexReg)
    when(multiply.io.in.fire) {
      stateReg := WaitMultiply
    }
  }

  when(stateReg === WaitMultiply) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      val nextFlags = flagsReg | multiply.io.out.bits.exceptionFlags
      flagsReg := nextFlags
      when(termIndexReg === 0.U) {
        accumulatorReg := multiply.io.out.bits.storedBits
        when(requestReg.nTerms === 1.U) {
          stateReg := LaunchScale
        }.otherwise {
          termIndexReg := 1.U
          stateReg := LaunchMultiply
        }
      }.otherwise {
        productReg := multiply.io.out.bits.storedBits
        stateReg := LaunchAdd
      }
    }
  }

  when(stateReg === LaunchAdd) {
    add.io.in.valid := true.B
    add.io.in.bits.lhsBits := accumulatorReg
    add.io.in.bits.rhsBits := productReg
    when(add.io.in.fire) {
      stateReg := WaitAdd
    }
  }

  when(stateReg === WaitAdd) {
    add.io.out.ready := true.B
    when(add.io.out.fire) {
      accumulatorReg := add.io.out.bits.storedBits
      flagsReg := flagsReg | add.io.out.bits.exceptionFlags
      when(termIndexReg === requestReg.nTerms - 1.U) {
        stateReg := LaunchScale
      }.otherwise {
        termIndexReg := termIndexReg + 1.U
        stateReg := LaunchMultiply
      }
    }
  }

  when(stateReg === LaunchScale) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := accumulatorReg
    multiply.io.in.bits.rhsBits := requestReg.finalScaleBits
    when(multiply.io.in.fire) {
      stateReg := WaitScale
    }
  }

  when(stateReg === WaitScale) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      val allFlags = flagsReg | multiply.io.out.bits.exceptionFlags
      val resultFinite = finite(multiply.io.out.bits.storedBits)
      val resultValid = resultFinite && !allFlags(4, 2).orR
      resultReg.storedBits :=
        Mux(resultValid, multiply.io.out.bits.storedBits, 0.U)
      resultReg.isValid := resultValid
      resultReg.exceptionFlags := allFlags
      stateReg := Result
    }
  }

  when(stateReg === Result && io.out.fire) {
    stateReg := Idle
  }
}

object EmitBinary32LinearCombination6Rne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32LinearCombinationRne(6),
    Array("--target-dir", "build/binary32_linear_combination6_rne"))
}
