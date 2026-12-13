/*
 * ReMoZ | mgard | MgardFp32MassRestrictionLevel64
 *
 * - Inputs: cfg (MgardFp32LevelCommand64), in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.mgard

import chisel3._
import chisel3.util.{Decoupled, Valid}
import modularhwcomp.prediction.{
  Binary32RestrictionPairAddRne,
  Binary32TridiagonalRowApplyRne
}
import modularhwcomp.protocol.{SampleBeat, StreamStatus}

/** Exact mass-application and restriction schedules for the selected mesh. */
object MgardFp32MassRestrictionSchedule64 {
  final case class MassRow(
      level: Int,
      targetAddress: Int,
      lowerAddress: Int,
      centerAddress: Int,
      upperAddress: Int,
      lowerCoefficientBits: BigInt,
      diagonalCoefficientBits: BigInt,
      upperCoefficientBits: BigInt,
      hasLower: Boolean,
      hasUpper: Boolean)

  private def f32(value: Float): Float = value
  private def add(lhs: Float, rhs: Float): Float = f32(lhs + rhs)
  private def sub(lhs: Float, rhs: Float): Float = f32(lhs - rhs)
  private def div(lhs: Float, rhs: Float): Float = f32(lhs / rhs)
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
  private def value(word: BigInt): Float =
    java.lang.Float.intBitsToFloat(word.toInt)

  private val addresses =
    MgardFp32ProlongationSchedule64.AddressByOriginalIndex
  private val coordinates =
    MgardFp32ProlongationSchedule64.CoordinateBits.map(value)

  val MassRows: IndexedSeq[MassRow] = (1 to 6).flatMap { level =>
    val positions = MgardFp32ProlongationSchedule64.indices(level)
    positions.indices.map { rowIndex =>
      val hasLower = rowIndex > 0
      val hasUpper = rowIndex < positions.size - 1
      val lowerIndex = if (hasLower) positions(rowIndex - 1)
        else positions(rowIndex)
      val centerIndex = positions(rowIndex)
      val upperIndex = if (hasUpper) positions(rowIndex + 1)
        else positions(rowIndex)
      val leftWidth = if (hasLower)
        sub(coordinates(centerIndex), coordinates(lowerIndex)) else 0.0F
      val rightWidth = if (hasUpper)
        sub(coordinates(upperIndex), coordinates(centerIndex)) else 0.0F
      val diagonal = if (!hasLower) div(rightWidth, 3.0F)
        else if (!hasUpper) div(leftWidth, 3.0F)
        else div(add(leftWidth, rightWidth), 3.0F)
      MassRow(
        level,
        addresses(centerIndex),
        addresses(lowerIndex),
        addresses(centerIndex),
        addresses(upperIndex),
        bits(if (hasLower) div(leftWidth, 6.0F) else 0.0F),
        bits(diagonal),
        bits(if (hasUpper) div(rightWidth, 6.0F) else 0.0F),
        hasLower,
        hasUpper)
    }
  }

  val MassStartByLevel: IndexedSeq[Int] = (0 to 6).map { level =>
    if (level == 0) 0 else MassRows.indexWhere(_.level == level)
  }
  val MassLastByLevel: IndexedSeq[Int] = (0 to 6).map { level =>
    if (level == 0) 0 else MassRows.lastIndexWhere(_.level == level)
  }
  val RestrictionStartByLevel: IndexedSeq[Int] =
    MgardFp32ProlongationSchedule64.StartByLevel
  val RestrictionLastByLevel: IndexedSeq[Int] =
    MgardFp32ProlongationSchedule64.LastByLevel

  require(MassRows.size == 131)
  require((1 to 6).forall(level =>
    MassRows.count(_.level == level) ==
      MgardFp32ProlongationSchedule64.Shapes(level)))
}

/**
  * Applies MGARD 1.6.0 mass multiplication followed by fine-to-coarse
  * restriction for one hierarchy level.
  *
  * A complete 64-value frame arrives in MGARD shuffled-address order. The
  * family controller publishes only the fixed mesh/address schedule: generic
  * `Binary32TridiagonalRowApplyRne` performs every mass row, then generic
  * `Binary32RestrictionPairAddRne` scatters each new-node contribution into
  * its two coarse neighbors. Values outside the selected mesh pass through.
  */
class MgardFp32MassRestrictionLevel64 extends Module {
  private object State extends ChiselEnum {
    val AwaitCommand, Load, PrepareMass, SubmitMass, WaitMass,
        PrepareRestriction, SubmitRestriction, WaitRestriction, Output = Value
  }
  import State._
  import MgardFp32MassRestrictionSchedule64._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LevelCommand64))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val sourceValues = Reg(Vec(64, UInt(32.W)))
  private val values = Reg(Vec(64, UInt(32.W)))
  private val stateReg = RegInit(AwaitCommand)
  private val levelReg = Reg(UInt(3.W))
  private val inputIndexReg = RegInit(0.U(6.W))
  private val outputIndexReg = RegInit(0.U(6.W))
  private val massIndexReg = RegInit(0.U(8.W))
  private val restrictionIndexReg = RegInit(0.U(6.W))
  private val row = Module(new Binary32TridiagonalRowApplyRne)
  private val restriction = Module(new Binary32RestrictionPairAddRne)
  private val massRequestReg = Reg(chiselTypeOf(row.io.in.bits))
  private val massTargetReg = Reg(UInt(6.W))
  private val restrictionRequestReg = Reg(chiselTypeOf(restriction.io.in.bits))
  private val restrictionLeftReg = Reg(UInt(6.W))
  private val restrictionRightReg = Reg(UInt(6.W))

  private val massTargets = VecInit(MassRows.map(_.targetAddress.U(6.W)))
  private val massLowers = VecInit(MassRows.map(_.lowerAddress.U(6.W)))
  private val massCenters = VecInit(MassRows.map(_.centerAddress.U(6.W)))
  private val massUppers = VecInit(MassRows.map(_.upperAddress.U(6.W)))
  private val massLowerCoefficients = VecInit(
    MassRows.map(_.lowerCoefficientBits.U(32.W)))
  private val massDiagonalCoefficients = VecInit(
    MassRows.map(_.diagonalCoefficientBits.U(32.W)))
  private val massUpperCoefficients = VecInit(
    MassRows.map(_.upperCoefficientBits.U(32.W)))
  private val massHasLower = VecInit(MassRows.map(_.hasLower.B))
  private val massHasUpper = VecInit(MassRows.map(_.hasUpper.B))
  private val massStarts = VecInit(MassStartByLevel.map(_.U(8.W)))
  private val massLasts = VecInit(MassLastByLevel.map(_.U(8.W)))
  private val restrictionStarts = VecInit(
    RestrictionStartByLevel.map(_.U(6.W)))
  private val restrictionLasts = VecInit(
    RestrictionLastByLevel.map(_.U(6.W)))

  private val restrictionOperations =
    MgardFp32ProlongationSchedule64.Operations
  private val restrictionMiddles = VecInit(
    restrictionOperations.map(_.targetAddress.U(6.W)))
  private val restrictionLefts = VecInit(
    restrictionOperations.map(_.leftAddress.U(6.W)))
  private val restrictionRights = VecInit(
    restrictionOperations.map(_.rightAddress.U(6.W)))
  private val restrictionLeftWeights = VecInit(
    restrictionOperations.map(_.leftWeightBits.U(32.W)))
  private val restrictionRightWeights = VecInit(
    restrictionOperations.map(_.rightWeightBits.U(32.W)))
  private val restrictionReciprocals = VecInit(
    restrictionOperations.map(_.reciprocalWidthBits.U(32.W)))

  private val selectedMassTarget = massTargets(massIndexReg)
  private val selectedRestrictionMiddle =
    restrictionMiddles(restrictionIndexReg)
  private val selectedRestrictionLeft = restrictionLefts(restrictionIndexReg)
  private val selectedRestrictionRight =
    restrictionRights(restrictionIndexReg)

  private val commandValid = io.cfg.bits.level >= 1.U &&
    io.cfg.bits.level <= 6.U
  private val expectedFrameStart = inputIndexReg === 0.U
  private val expectedFrameEnd = inputIndexReg === 63.U
  private val inputShapeValid = io.in.bits.nSamples === 1.U &&
    io.in.bits.frameStart === expectedFrameStart &&
    io.in.bits.frameEnd === expectedFrameEnd &&
    io.in.bits.samples(0)(30, 23) =/= 255.U
  private val arithmeticError =
    (stateReg === WaitMass && row.io.out.valid && !row.io.out.bits.isValid) ||
      (stateReg === WaitRestriction && restriction.io.out.valid &&
        !restriction.io.out.bits.isValid)

  io.cfg.ready := stateReg === AwaitCommand
  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Output
  io.out.bits.samples(0) := values(outputIndexReg)
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputIndexReg === 0.U
  io.out.bits.frameEnd := outputIndexReg === 63.U

  row.io.in.valid := stateReg === SubmitMass
  row.io.in.bits := massRequestReg
  row.io.out.ready := stateReg === WaitMass

  restriction.io.in.valid := stateReg === SubmitRestriction
  restriction.io.in.bits := restrictionRequestReg
  restriction.io.out.ready := stateReg === WaitRestriction

  private val commandError = io.cfg.fire && !commandValid
  private val frameError = io.in.fire && !inputShapeValid
  io.error.valid := commandError || frameError || arithmeticError
  io.error.bits := Mux(
    arithmeticError, StreamStatus.ArithmeticOverflow,
    Mux(commandError, StreamStatus.UnsupportedConfig,
      StreamStatus.ProtocolViolation))

  when(io.cfg.fire && commandValid) {
    levelReg := io.cfg.bits.level
    inputIndexReg := 0.U
    stateReg := Load
  }
  when(io.in.fire) {
    when(!inputShapeValid) {
      inputIndexReg := 0.U
      stateReg := AwaitCommand
    }.otherwise {
      sourceValues(inputIndexReg) := io.in.bits.samples(0)
      values(inputIndexReg) := io.in.bits.samples(0)
      when(inputIndexReg === 63.U) {
        massIndexReg := massStarts(levelReg)
        stateReg := PrepareMass
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
      }
    }
  }

  // Prefetch each static mass row before the generic row arithmetic. The
  // additional cycle separates hierarchy/address decode from floating-point
  // arithmetic without changing the MGARD schedule or numerical semantics.
  when(stateReg === PrepareMass) {
    massTargetReg := selectedMassTarget
    massRequestReg.lowerValueBits := sourceValues(massLowers(massIndexReg))
    massRequestReg.centerValueBits := sourceValues(massCenters(massIndexReg))
    massRequestReg.upperValueBits := sourceValues(massUppers(massIndexReg))
    massRequestReg.lowerCoefficientBits := massLowerCoefficients(massIndexReg)
    massRequestReg.diagonalCoefficientBits := massDiagonalCoefficients(massIndexReg)
    massRequestReg.upperCoefficientBits := massUpperCoefficients(massIndexReg)
    massRequestReg.hasLower := massHasLower(massIndexReg)
    massRequestReg.hasUpper := massHasUpper(massIndexReg)
    stateReg := SubmitMass
  }
  when(stateReg === SubmitMass && row.io.in.fire) {
    stateReg := WaitMass
  }
  when(stateReg === WaitMass && row.io.out.valid) {
    when(!row.io.out.bits.isValid) {
      stateReg := AwaitCommand
    }.otherwise {
      values(massTargetReg) := row.io.out.bits.storedBits
      when(massIndexReg === massLasts(levelReg)) {
        restrictionIndexReg := restrictionStarts(levelReg)
        stateReg := PrepareRestriction
      }.otherwise {
        massIndexReg := massIndexReg + 1.U
        stateReg := PrepareMass
      }
    }
  }

  // Apply the same algorithm-transparent timing cut at the restriction edge;
  // only latency changes, while coefficient order and serialized data do not.
  when(stateReg === PrepareRestriction) {
    restrictionLeftReg := selectedRestrictionLeft
    restrictionRightReg := selectedRestrictionRight
    restrictionRequestReg.middleBits := values(selectedRestrictionMiddle)
    restrictionRequestReg.leftAccumulatorBits := values(selectedRestrictionLeft)
    restrictionRequestReg.rightAccumulatorBits := values(selectedRestrictionRight)
    restrictionRequestReg.leftWeightBits := restrictionLeftWeights(restrictionIndexReg)
    restrictionRequestReg.rightWeightBits := restrictionRightWeights(restrictionIndexReg)
    restrictionRequestReg.reciprocalWidthBits := restrictionReciprocals(restrictionIndexReg)
    stateReg := SubmitRestriction
  }

  when(stateReg === SubmitRestriction && restriction.io.in.fire) {
    stateReg := WaitRestriction
  }
  when(stateReg === WaitRestriction && restriction.io.out.valid) {
    when(!restriction.io.out.bits.isValid) {
      stateReg := AwaitCommand
    }.otherwise {
      values(restrictionLeftReg) := restriction.io.out.bits.leftBits
      values(restrictionRightReg) := restriction.io.out.bits.rightBits
      when(restrictionIndexReg === restrictionLasts(levelReg)) {
        outputIndexReg := 0.U
        stateReg := Output
      }.otherwise {
        restrictionIndexReg := restrictionIndexReg + 1.U
        stateReg := PrepareRestriction
      }
    }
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

object EmitMgardFp32MassRestrictionLevel64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32MassRestrictionLevel64,
    Array("--target-dir", "build/mgard_fp32_mass_restriction_level64"))
}
