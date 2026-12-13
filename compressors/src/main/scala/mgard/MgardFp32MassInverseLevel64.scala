/*
 * ReMoZ | mgard | MgardFp32MassInverseLevel64
 *
 * - Inputs: cfg (MgardFp32LevelCommand64), in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.mgard

import chisel3._
import chisel3.util.{Decoupled, Valid}
import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import modularhwcomp.quantization.Binary32TridiagonalSolveRne

/** Exact mass-matrix rows used by MGARD 1.6.0 on the selected mesh. */
object MgardFp32MassMatrixSchedule64 {
  final case class Row(
      level: Int,
      rowIndex: Int,
      valueAddress: Int,
      lowerBits: BigInt,
      diagonalBits: BigInt,
      upperBits: BigInt)

  private def f32(value: Float): Float = value
  private def add(lhs: Float, rhs: Float): Float = f32(lhs + rhs)
  private def sub(lhs: Float, rhs: Float): Float = f32(lhs - rhs)
  private def mul(lhs: Float, rhs: Float): Float = f32(lhs * rhs)
  private def div(lhs: Float, rhs: Float): Float = f32(lhs / rhs)
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def value(word: BigInt): Float =
    java.lang.Float.intBitsToFloat(word.toInt)

  private val coordinates =
    MgardFp32ProlongationSchedule64.CoordinateBits.map(value)
  private val addresses =
    MgardFp32ProlongationSchedule64.AddressByOriginalIndex

  val Rows: IndexedSeq[Row] = (1 to 6).flatMap { level =>
    val positions = MgardFp32ProlongationSchedule64.indices(level - 1)
    positions.indices.map { rowIndex =>
      val leftWidth = if (rowIndex == 0) 0.0F else sub(
        coordinates(positions(rowIndex)), coordinates(positions(rowIndex - 1)))
      val rightWidth = if (rowIndex == positions.size - 1) 0.0F else sub(
        coordinates(positions(rowIndex + 1)), coordinates(positions(rowIndex)))
      val lower = if (rowIndex == 0) 0.0F else div(leftWidth, 6.0F)
      val upper = if (rowIndex == positions.size - 1) 0.0F
        else div(rightWidth, 6.0F)
      val diagonal = if (rowIndex == 0) {
        div(mul(2.0F, rightWidth), 6.0F)
      } else if (rowIndex == positions.size - 1) {
        div(mul(2.0F, leftWidth), 6.0F)
      } else {
        div(mul(2.0F, add(leftWidth, rightWidth)), 6.0F)
      }
      Row(level, rowIndex, addresses(positions(rowIndex)),
        bits(lower), bits(diagonal), bits(upper))
    }
  }

  val StartByLevel: IndexedSeq[Int] = (0 to 6).map { level =>
    if (level == 0) 0 else Rows.indexWhere(_.level == level)
  }
  val OrderByLevel: IndexedSeq[Int] =
    (0 to 6).map(level => if (level == 0) 0
      else MgardFp32ProlongationSchedule64.Shapes(level - 1))

  require(Rows.size == 69)
  require((1 to 6).forall(level =>
    Rows.count(_.level == level) == OrderByLevel(level)))
}

/**
  * Applies MGARD's mass-matrix inverse at one selected hierarchy level.
  *
  * The wrapper accepts a complete 64-value shuffled-address frame. It gathers
  * the selected old-node values into coordinate row order, applies the solve,
  * and scatters the solutions back to their shuffled hierarchy addresses. All
  * other positions pass through unchanged. The family wrapper contributes only
  * the exact address/coefficient schedule and level selection, while arithmetic
  * and Thomas traversal are delegated to `Binary32TridiagonalSolveRne`.
  */
class MgardFp32MassInverseLevel64 extends Module {
  private object State extends ChiselEnum {
    val AwaitCommand, Load, SubmitOrder, PrepareRows, SubmitRows, Collect, Output = Value
  }
  import State._
  import MgardFp32MassMatrixSchedule64._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LevelCommand64))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val values = Reg(Vec(64, UInt(32.W)))
  private val stateReg = RegInit(AwaitCommand)
  private val levelReg = Reg(UInt(3.W))
  private val orderReg = Reg(UInt(6.W))
  private val inputIndexReg = RegInit(0.U(6.W))
  private val rowIndexReg = RegInit(0.U(6.W))
  private val outputIndexReg = RegInit(0.U(6.W))
  private val solver = Module(new Binary32TridiagonalSolveRne(64))
  private val requestReg = Reg(chiselTypeOf(solver.io.in.bits))

  private val starts = VecInit(StartByLevel.map(_.U(7.W)))
  private val orders = VecInit(OrderByLevel.map(_.U(6.W)))
  private val lowerWords = VecInit(Rows.map(_.lowerBits.U(32.W)))
  private val diagonalWords = VecInit(Rows.map(_.diagonalBits.U(32.W)))
  private val upperWords = VecInit(Rows.map(_.upperBits.U(32.W)))
  private val valueAddresses = VecInit(Rows.map(_.valueAddress.U(6.W)))
  private val selectedRow = starts(levelReg) + rowIndexReg
  private val selectedOutputRow = starts(levelReg) + solver.io.out.bits.rowIndex

  private val commandValid = io.cfg.bits.level >= 1.U &&
    io.cfg.bits.level <= 6.U
  private val expectedFrameStart = inputIndexReg === 0.U
  private val expectedFrameEnd = inputIndexReg === 63.U
  private val inputShapeValid = io.in.bits.nSamples === 1.U &&
    io.in.bits.frameStart === expectedFrameStart &&
    io.in.bits.frameEnd === expectedFrameEnd &&
    io.in.bits.samples(0)(30, 23) =/= 255.U

  io.cfg.ready := stateReg === AwaitCommand
  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Output
  io.out.bits.samples(0) := values(outputIndexReg)
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputIndexReg === 0.U
  io.out.bits.frameEnd := outputIndexReg === 63.U

  solver.io.cfg.valid := stateReg === SubmitOrder
  solver.io.cfg.bits.order := orderReg
  solver.io.in.valid := stateReg === SubmitRows
  solver.io.in.bits := requestReg
  solver.io.out.ready := stateReg === Collect

  private val commandError = io.cfg.fire && !commandValid
  private val frameError = io.in.fire && !inputShapeValid
  io.error.valid := commandError || frameError || solver.io.error.valid
  io.error.bits := Mux(
    solver.io.error.valid, solver.io.error.bits,
    Mux(commandError, StreamStatus.UnsupportedConfig,
      StreamStatus.ProtocolViolation))

  when(io.cfg.fire && commandValid) {
    levelReg := io.cfg.bits.level
    orderReg := orders(io.cfg.bits.level)
    inputIndexReg := 0.U
    stateReg := Load
  }
  when(io.in.fire) {
    when(!inputShapeValid) {
      inputIndexReg := 0.U
      stateReg := AwaitCommand
    }.otherwise {
      values(inputIndexReg) := io.in.bits.samples(0)
      when(inputIndexReg === 63.U) {
        stateReg := SubmitOrder
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
      }
    }
  }
  when(stateReg === SubmitOrder && solver.io.cfg.fire) {
    rowIndexReg := 0.U
    stateReg := PrepareRows
  }
  // Register one scheduled Thomas row before handing it to the generic solve.
  // The prefetch cycle is an elastic timing cut only; row order, coefficients,
  // rounding points, and the reciprocal output stream remain unchanged.
  when(stateReg === PrepareRows) {
    requestReg.rowIndex := rowIndexReg
    requestReg.lowerBits := lowerWords(selectedRow)
    requestReg.diagonalBits := diagonalWords(selectedRow)
    requestReg.upperBits := upperWords(selectedRow)
    requestReg.rhsBits := values(valueAddresses(selectedRow))
    requestReg.last := rowIndexReg === orderReg - 1.U
    stateReg := SubmitRows
  }
  when(stateReg === SubmitRows && solver.io.in.fire) {
    when(rowIndexReg === orderReg - 1.U) {
      stateReg := Collect
    }.otherwise {
      rowIndexReg := rowIndexReg + 1.U
      stateReg := PrepareRows
    }
  }
  when(stateReg === Collect && solver.io.out.fire) {
    values(valueAddresses(selectedOutputRow)) := solver.io.out.bits.valueBits
    when(solver.io.out.bits.last) {
      outputIndexReg := 0.U
      stateReg := Output
    }
  }
  when(solver.io.error.valid) {
    inputIndexReg := 0.U
    stateReg := AwaitCommand
  }
  when(io.out.fire) {
    when(outputIndexReg === 63.U) {
      outputIndexReg := 0.U
      stateReg := AwaitCommand
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
    }
  }
}

object EmitMgardFp32MassInverseLevel64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32MassInverseLevel64,
    Array("--target-dir", "build/mgard_fp32_mass_inverse_level64"))
}
