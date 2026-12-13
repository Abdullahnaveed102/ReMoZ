/*
 * ReMoZ | prediction | Binary32TridiagonalRowApplyRne
 *
 * - Input: in (Binary32TridiagonalRowApplyRneRequest).
 * - Output: out (Binary32TridiagonalRowApplyRneResult).
 */

package modularhwcomp.prediction

import chisel3._
import chisel3.util.{Decoupled, Enum}
import modularhwcomp.quantization.{Binary32AddSubRneIterative, Binary32MultiplyChoice}

/** One optional-lower/center/optional-upper tridiagonal row. */
final class Binary32TridiagonalRowApplyRneRequest extends Bundle {
  val lowerValueBits = UInt(32.W)
  val centerValueBits = UInt(32.W)
  val upperValueBits = UInt(32.W)
  val lowerCoefficientBits = UInt(32.W)
  val diagonalCoefficientBits = UInt(32.W)
  val upperCoefficientBits = UInt(32.W)
  val hasLower = Bool()
  val hasUpper = Bool()
}

/** Separately rounded row result and accumulated IEEE status. */
final class Binary32TridiagonalRowApplyRneResult extends Bundle {
  val storedBits = UInt(32.W)
  val isValid = Bool()
  val exceptionFlags = UInt(5.W)
}

/**
  * Generic ordered binary32 tridiagonal matrix-row application.
  *
  * Interior rows evaluate `(lower*a + center*b) + upper*c`; the first row
  * evaluates `center*b + upper*c`, and the last evaluates `lower*a + center*b`.
  * Every multiply and add is independently rounded to nearest-even binary32,
  * with no FMA contraction. Optional neighbors are skipped rather than
  * multiplied by zero, preserving endpoint operation order and signed-zero
  * behavior. One multiplier and one adder are time-shared to keep the reusable
  * primitive independent of any matrix size, address map, or compressor.
  */
class Binary32TridiagonalRowApplyRne(multiplyChoice: Binary32MultiplyChoice) extends Module {
  def this() = this(Binary32MultiplyChoice.Iterative)
  private val idle :: submitLower :: waitLower :: submitCenter :: waitCenter :: submitFirstAdd :: waitFirstAdd :: submitUpper :: waitUpper :: submitFinalAdd :: waitFinalAdd :: output :: Nil = Enum(12)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32TridiagonalRowApplyRneRequest))
    val out = Decoupled(new Binary32TridiagonalRowApplyRneResult)
  })

  private val stateReg = RegInit(idle)
  private val requestReg = Reg(new Binary32TridiagonalRowApplyRneRequest)
  private val accumulatorReg = Reg(UInt(32.W))
  private val termReg = Reg(UInt(32.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val resultReg = Reg(new Binary32TridiagonalRowApplyRneResult)
  private val multiply = Binary32MultiplyChoice.bind(multiplyChoice, "multiply")
  private val add = Module(new Binary32AddSubRneIterative)

  private def finite(word: UInt): Bool = word(30, 23) =/= 255.U
  private val inputAccepted =
    finite(io.in.bits.lowerValueBits) &&
      finite(io.in.bits.centerValueBits) &&
      finite(io.in.bits.upperValueBits) &&
      finite(io.in.bits.lowerCoefficientBits) &&
      finite(io.in.bits.diagonalCoefficientBits) &&
      finite(io.in.bits.upperCoefficientBits)

  io.in.ready := stateReg === idle
  io.out.valid := stateReg === output
  io.out.bits := resultReg

  multiply.io.in.valid := stateReg === submitLower ||
    stateReg === submitCenter || stateReg === submitUpper
  multiply.io.in.bits.lhsBits := Mux(
    stateReg === submitLower, requestReg.lowerValueBits,
    Mux(stateReg === submitCenter, requestReg.centerValueBits,
      requestReg.upperValueBits))
  multiply.io.in.bits.rhsBits := Mux(
    stateReg === submitLower, requestReg.lowerCoefficientBits,
    Mux(stateReg === submitCenter, requestReg.diagonalCoefficientBits,
      requestReg.upperCoefficientBits))
  multiply.io.out.ready := stateReg === waitLower ||
    stateReg === waitCenter || stateReg === waitUpper

  add.io.in.valid := stateReg === submitFirstAdd ||
    stateReg === submitFinalAdd
  add.io.in.bits.lhsBits := accumulatorReg
  add.io.in.bits.rhsBits := termReg
  add.io.in.bits.subtract := false.B
  add.io.out.ready := stateReg === waitFirstAdd ||
    stateReg === waitFinalAdd

  when(stateReg === idle && io.in.fire) {
    when(inputAccepted) {
      requestReg := io.in.bits
      flagsReg := 0.U
      stateReg := Mux(io.in.bits.hasLower, submitLower, submitCenter)
    }.otherwise {
      resultReg.storedBits := 0.U
      resultReg.isValid := false.B
      resultReg.exceptionFlags := 0.U
      stateReg := output
    }
  }
  when(stateReg === submitLower && multiply.io.in.fire) {
    stateReg := waitLower
  }
  when(stateReg === waitLower && multiply.io.out.fire) {
    accumulatorReg := multiply.io.out.bits.storedBits
    flagsReg := multiply.io.out.bits.exceptionFlags
    stateReg := submitCenter
  }
  when(stateReg === submitCenter && multiply.io.in.fire) {
    stateReg := waitCenter
  }
  when(stateReg === waitCenter && multiply.io.out.fire) {
    flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
    when(requestReg.hasLower) {
      termReg := multiply.io.out.bits.storedBits
      stateReg := submitFirstAdd
    }.otherwise {
      accumulatorReg := multiply.io.out.bits.storedBits
      stateReg := Mux(requestReg.hasUpper, submitUpper, output)
      when(!requestReg.hasUpper) {
        val allFlags = flagsReg | multiply.io.out.bits.exceptionFlags
        val valid = !allFlags(4, 2).orR &&
          finite(multiply.io.out.bits.storedBits)
        resultReg.storedBits := Mux(
          valid, multiply.io.out.bits.storedBits, 0.U)
        resultReg.isValid := valid
        resultReg.exceptionFlags := allFlags
      }
    }
  }
  when(stateReg === submitFirstAdd && add.io.in.fire) {
    stateReg := waitFirstAdd
  }
  when(stateReg === waitFirstAdd && add.io.out.fire) {
    accumulatorReg := add.io.out.bits.storedBits
    flagsReg := flagsReg | add.io.out.bits.exceptionFlags
    stateReg := Mux(requestReg.hasUpper, submitUpper, output)
    when(!requestReg.hasUpper) {
      val allFlags = flagsReg | add.io.out.bits.exceptionFlags
      val valid = !allFlags(4, 2).orR && finite(add.io.out.bits.storedBits)
      resultReg.storedBits := Mux(valid, add.io.out.bits.storedBits, 0.U)
      resultReg.isValid := valid
      resultReg.exceptionFlags := allFlags
    }
  }
  when(stateReg === submitUpper && multiply.io.in.fire) {
    stateReg := waitUpper
  }
  when(stateReg === waitUpper && multiply.io.out.fire) {
    termReg := multiply.io.out.bits.storedBits
    flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
    stateReg := submitFinalAdd
  }
  when(stateReg === submitFinalAdd && add.io.in.fire) {
    stateReg := waitFinalAdd
  }
  when(stateReg === waitFinalAdd && add.io.out.fire) {
    val allFlags = flagsReg | add.io.out.bits.exceptionFlags
    val valid = !allFlags(4, 2).orR && finite(add.io.out.bits.storedBits)
    resultReg.storedBits := Mux(valid, add.io.out.bits.storedBits, 0.U)
    resultReg.isValid := valid
    resultReg.exceptionFlags := allFlags
    stateReg := output
  }
  when(stateReg === output && io.out.fire) {
    stateReg := idle
  }
}

object EmitBinary32TridiagonalRowApplyRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32TridiagonalRowApplyRne,
    Array("--target-dir", "build/binary32_tridiagonal_row_apply_rne"))
}
