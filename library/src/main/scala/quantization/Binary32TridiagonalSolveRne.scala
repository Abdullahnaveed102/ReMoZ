/*
 * ReMoZ | quantization | Binary32TridiagonalSolveRne
 *
 * - Inputs: cfg (Binary32TridiagonalOrder), in (Binary32TridiagonalRow).
 * - Outputs: out (Binary32TridiagonalSolution), error (StreamStatus).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.{Decoupled, Enum, RegEnable, Valid, log2Ceil}
import modularhwcomp.protocol.StreamStatus

/** Runtime order for one bounded tridiagonal system. */
final class Binary32TridiagonalOrder(val orderBits: Int) extends Bundle {
  val order = UInt(orderBits.W)
}

/** One indexed row of a binary32 tridiagonal system. */
final class Binary32TridiagonalRow(val indexBits: Int) extends Bundle {
  val rowIndex = UInt(indexBits.W)
  val lowerBits = UInt(32.W)
  val diagonalBits = UInt(32.W)
  val upperBits = UInt(32.W)
  val rhsBits = UInt(32.W)
  val last = Bool()
}

/** One indexed solution value. */
final class Binary32TridiagonalSolution(val indexBits: Int) extends Bundle {
  val rowIndex = UInt(indexBits.W)
  val valueBits = UInt(32.W)
  val last = Bool()
}

/**
  * Bounded, reusable binary32 Thomas tridiagonal solver.
  *
  * Rows arrive in increasing index order after an explicit runtime order. The
  * forward sweep computes the modified diagonal and RHS; the backward sweep
  * emits the solution in increasing index order after all values are ready.
  * One correctly-rounded divider, multiplier, and subtractor are time-shared,
  * preserving the standard Thomas operation order without FMA contraction.
  *
  * This service is intentionally independent of MGARD. MGARD supplies its
  * uniform-mesh mass-matrix coefficients through a family wrapper; other
  * interpolation, spline, or transform pipelines may supply different rows.
  */
class Binary32TridiagonalSolveRne(val maxOrder: Int = 64) extends Module {
  require(maxOrder >= 2, "tridiagonal solver maxOrder must be at least two")
  private val indexBits = math.max(1, log2Ceil(maxOrder))
  private val orderBits = math.max(1, log2Ceil(maxOrder + 1))

  private object State extends ChiselEnum {
    val AwaitOrder, Load,
        SubmitWeight, WaitWeight,
        SubmitDiagonalProduct, WaitDiagonalProduct,
        SubmitDiagonalSubtract, WaitDiagonalSubtract,
        SubmitRhsProduct, WaitRhsProduct,
        SubmitRhsSubtract, WaitRhsSubtract,
        SubmitLastDivide, WaitLastDivide,
        SubmitBackProduct, WaitBackProduct,
        SubmitBackSubtract, WaitBackSubtract,
        SubmitBackDivide, WaitBackDivide,
        Output = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Binary32TridiagonalOrder(orderBits)))
    val in = Flipped(Decoupled(new Binary32TridiagonalRow(indexBits)))
    val out = Decoupled(new Binary32TridiagonalSolution(indexBits))
    val error = Valid(StreamStatus())
  })

  private val lower = Reg(Vec(maxOrder, UInt(32.W)))
  private val diagonal = Reg(Vec(maxOrder, UInt(32.W)))
  private val upper = Reg(Vec(maxOrder, UInt(32.W)))
  private val rhs = Reg(Vec(maxOrder, UInt(32.W)))
  private val solution = Reg(Vec(maxOrder, UInt(32.W)))

  private val stateReg = RegInit(AwaitOrder)
  private val orderReg = Reg(UInt(orderBits.W))
  private val rowIndexReg = RegInit(0.U(indexBits.W))
  private val workIndexReg = RegInit(0.U(indexBits.W))
  private val outputIndexReg = RegInit(0.U(indexBits.W))
  private val weightReg = Reg(UInt(32.W))
  private val temporaryReg = Reg(UInt(32.W))

  private val divide = Module(new Binary32DivRne)
  private val multiply = Module(new Binary32MulRneIterative)
  private val subtract = Module(new Binary32AddSubRneIterative)

  private def finite(word: UInt): Bool = word(30, 23) =/= 255.U
  private def arithmeticGood(word: UInt, flags: UInt): Bool =
    finite(word) && !flags(4, 2).orR

  private val orderAccepted = io.cfg.bits.order >= 2.U &&
    io.cfg.bits.order <= maxOrder.U
  private val expectedLastRow = rowIndexReg === orderReg - 1.U
  private val rowAccepted = io.in.bits.rowIndex === rowIndexReg &&
    io.in.bits.last === expectedLastRow &&
    finite(io.in.bits.lowerBits) && finite(io.in.bits.diagonalBits) &&
    finite(io.in.bits.upperBits) && finite(io.in.bits.rhsBits)

  io.cfg.ready := stateReg === AwaitOrder
  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Output
  io.out.bits.rowIndex := outputIndexReg
  io.out.bits.valueBits := solution(outputIndexReg)
  io.out.bits.last := outputIndexReg === orderReg - 1.U

  private val submitWeight = stateReg === SubmitWeight
  private val submitLastDivide = stateReg === SubmitLastDivide
  private val submitBackDivide = stateReg === SubmitBackDivide
  divide.io.in.valid := submitWeight || submitLastDivide || submitBackDivide
  divide.io.in.bits.numeratorBits := Mux(
    submitWeight, lower(workIndexReg),
    Mux(submitLastDivide, rhs(workIndexReg), temporaryReg))
  divide.io.in.bits.denominatorBits := Mux(
    submitWeight, diagonal(workIndexReg - 1.U), diagonal(workIndexReg))
  divide.io.out.ready := stateReg === WaitWeight ||
    stateReg === WaitLastDivide || stateReg === WaitBackDivide

  private val submitDiagonalProduct = stateReg === SubmitDiagonalProduct
  private val submitRhsProduct = stateReg === SubmitRhsProduct
  private val submitBackProduct = stateReg === SubmitBackProduct
  multiply.io.in.valid := submitDiagonalProduct || submitRhsProduct ||
    submitBackProduct
  multiply.io.in.bits.lhsBits := Mux(
    submitBackProduct, upper(workIndexReg), weightReg)
  multiply.io.in.bits.rhsBits := Mux(
    submitDiagonalProduct, upper(workIndexReg - 1.U),
    Mux(submitRhsProduct, rhs(workIndexReg - 1.U),
      solution(workIndexReg + 1.U)))
  multiply.io.out.ready := stateReg === WaitDiagonalProduct ||
    stateReg === WaitRhsProduct || stateReg === WaitBackProduct

  private val submitDiagonalSubtract = stateReg === SubmitDiagonalSubtract
  private val submitRhsSubtract = stateReg === SubmitRhsSubtract
  private val submitBackSubtract = stateReg === SubmitBackSubtract
  subtract.io.in.valid := submitDiagonalSubtract || submitRhsSubtract ||
    submitBackSubtract
  subtract.io.in.bits.lhsBits := Mux(
    submitDiagonalSubtract, diagonal(workIndexReg), rhs(workIndexReg))
  subtract.io.in.bits.rhsBits := temporaryReg
  subtract.io.in.bits.subtract := true.B
  subtract.io.out.ready := stateReg === WaitDiagonalSubtract ||
    stateReg === WaitRhsSubtract || stateReg === WaitBackSubtract

  private val divideError = divide.io.out.valid && (
    (stateReg === WaitWeight || stateReg === WaitLastDivide ||
      stateReg === WaitBackDivide) &&
      !arithmeticGood(divide.io.out.bits.storedBits,
        divide.io.out.bits.exceptionFlags))
  private val multiplyError = multiply.io.out.valid && (
    (stateReg === WaitDiagonalProduct || stateReg === WaitRhsProduct ||
      stateReg === WaitBackProduct) &&
      !arithmeticGood(multiply.io.out.bits.storedBits,
        multiply.io.out.bits.exceptionFlags))
  private val subtractError = subtract.io.out.valid && (
    (stateReg === WaitDiagonalSubtract || stateReg === WaitRhsSubtract ||
      stateReg === WaitBackSubtract) &&
      !arithmeticGood(subtract.io.out.bits.storedBits,
        subtract.io.out.bits.exceptionFlags))
  private val arithmeticError = divideError || multiplyError || subtractError
  private val orderError = io.cfg.fire && !orderAccepted
  private val rowError = io.in.fire && !rowAccepted
  private val errorValid = orderError || rowError || arithmeticError
  private val errorBits = Mux(
    arithmeticError, StreamStatus.ArithmeticOverflow,
    Mux(orderError, StreamStatus.UnsupportedConfig,
      StreamStatus.ProtocolViolation))
  private val errorValidReg = RegNext(errorValid, false.B)
  private val errorBitsReg = RegEnable(errorBits, errorValid)
  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg

  when(io.cfg.fire && orderAccepted) {
    orderReg := io.cfg.bits.order
    rowIndexReg := 0.U
    stateReg := Load
  }
  when(io.in.fire) {
    when(!rowAccepted) {
      rowIndexReg := 0.U
      stateReg := AwaitOrder
    }.otherwise {
      lower(rowIndexReg) := io.in.bits.lowerBits
      diagonal(rowIndexReg) := io.in.bits.diagonalBits
      upper(rowIndexReg) := io.in.bits.upperBits
      rhs(rowIndexReg) := io.in.bits.rhsBits
      when(expectedLastRow) {
        workIndexReg := 1.U
        stateReg := SubmitWeight
      }.otherwise {
        rowIndexReg := rowIndexReg + 1.U
      }
    }
  }

  when(stateReg === SubmitWeight && divide.io.in.fire) {
    stateReg := WaitWeight
  }
  when(stateReg === WaitWeight && divide.io.out.fire) {
    when(divideError) { stateReg := AwaitOrder }
      .otherwise {
        weightReg := divide.io.out.bits.storedBits
        stateReg := SubmitDiagonalProduct
      }
  }
  when(stateReg === SubmitDiagonalProduct && multiply.io.in.fire) {
    stateReg := WaitDiagonalProduct
  }
  when(stateReg === WaitDiagonalProduct && multiply.io.out.fire) {
    when(multiplyError) { stateReg := AwaitOrder }
      .otherwise {
        temporaryReg := multiply.io.out.bits.storedBits
        stateReg := SubmitDiagonalSubtract
      }
  }
  when(stateReg === SubmitDiagonalSubtract && subtract.io.in.fire) {
    stateReg := WaitDiagonalSubtract
  }
  when(stateReg === WaitDiagonalSubtract && subtract.io.out.fire) {
    when(subtractError) { stateReg := AwaitOrder }
      .otherwise {
        diagonal(workIndexReg) := subtract.io.out.bits.storedBits
        stateReg := SubmitRhsProduct
      }
  }
  when(stateReg === SubmitRhsProduct && multiply.io.in.fire) {
    stateReg := WaitRhsProduct
  }
  when(stateReg === WaitRhsProduct && multiply.io.out.fire) {
    when(multiplyError) { stateReg := AwaitOrder }
      .otherwise {
        temporaryReg := multiply.io.out.bits.storedBits
        stateReg := SubmitRhsSubtract
      }
  }
  when(stateReg === SubmitRhsSubtract && subtract.io.in.fire) {
    stateReg := WaitRhsSubtract
  }
  when(stateReg === WaitRhsSubtract && subtract.io.out.fire) {
    when(subtractError) { stateReg := AwaitOrder }
      .otherwise {
        rhs(workIndexReg) := subtract.io.out.bits.storedBits
        when(workIndexReg === orderReg - 1.U) {
          stateReg := SubmitLastDivide
        }.otherwise {
          workIndexReg := workIndexReg + 1.U
          stateReg := SubmitWeight
        }
      }
  }
  when(stateReg === SubmitLastDivide && divide.io.in.fire) {
    stateReg := WaitLastDivide
  }
  when(stateReg === WaitLastDivide && divide.io.out.fire) {
    when(divideError) { stateReg := AwaitOrder }
      .otherwise {
        solution(workIndexReg) := divide.io.out.bits.storedBits
        workIndexReg := workIndexReg - 1.U
        stateReg := SubmitBackProduct
      }
  }
  when(stateReg === SubmitBackProduct && multiply.io.in.fire) {
    stateReg := WaitBackProduct
  }
  when(stateReg === WaitBackProduct && multiply.io.out.fire) {
    when(multiplyError) { stateReg := AwaitOrder }
      .otherwise {
        temporaryReg := multiply.io.out.bits.storedBits
        stateReg := SubmitBackSubtract
      }
  }
  when(stateReg === SubmitBackSubtract && subtract.io.in.fire) {
    stateReg := WaitBackSubtract
  }
  when(stateReg === WaitBackSubtract && subtract.io.out.fire) {
    when(subtractError) { stateReg := AwaitOrder }
      .otherwise {
        temporaryReg := subtract.io.out.bits.storedBits
        stateReg := SubmitBackDivide
      }
  }
  when(stateReg === SubmitBackDivide && divide.io.in.fire) {
    stateReg := WaitBackDivide
  }
  when(stateReg === WaitBackDivide && divide.io.out.fire) {
    when(divideError) { stateReg := AwaitOrder }
      .otherwise {
        solution(workIndexReg) := divide.io.out.bits.storedBits
        when(workIndexReg === 0.U) {
          outputIndexReg := 0.U
          stateReg := Output
        }.otherwise {
          workIndexReg := workIndexReg - 1.U
          stateReg := SubmitBackProduct
        }
      }
  }
  when(io.out.fire) {
    when(outputIndexReg === orderReg - 1.U) {
      outputIndexReg := 0.U
      stateReg := AwaitOrder
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
    }
  }
}

object EmitBinary32TridiagonalSolve64Rne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32TridiagonalSolveRne(64),
    Array("--target-dir", "build/binary32_tridiagonal_solve64_rne"))
}
