/*
 * ReMoZ | mgard | MgardFp32ProlongationLevel64
 *
 * - Inputs: cfg (MgardFp32LevelCommand64), in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.mgard

import chisel3._
import chisel3.util.{Decoupled, Enum, Valid}
import modularhwcomp.prediction.Binary32WeightedInterpolationAddRne
import modularhwcomp.protocol.{SampleBeat, StreamStatus}

/** One selected hierarchy level; valid levels are one through six. */
final class MgardFp32LevelCommand64 extends Bundle {
  val level = UInt(3.W)
}

/** Exact compile-time interpolation schedule for the pinned uniform mesh. */
object MgardFp32ProlongationSchedule64 {
  final case class Operation(
      level: Int,
      targetAddress: Int,
      leftAddress: Int,
      rightAddress: Int,
      leftWeightBits: BigInt,
      rightWeightBits: BigInt,
      reciprocalWidthBits: BigInt)

  private def f32(value: Float): Float = value
  private def sub(lhs: Float, rhs: Float): Float = f32(lhs - rhs)
  private def div(lhs: Float, rhs: Float): Float = f32(lhs / rhs)
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  val Shapes: IndexedSeq[Int] =
    MgardFp32HierarchyProfile64.LevelShapes.toIndexedSeq
  val AddressByOriginalIndex: Map[Int, Int] =
    MgardFp32HierarchyProfile64.AddressOrder.zipWithIndex.toMap
  private val spacing = div(1.0F, 63.0F)
  val CoordinateBits: IndexedSeq[BigInt] =
    (0 until 64).map(index => bits(f32(index.toFloat * spacing)))
  private val coordinates: IndexedSeq[Float] = CoordinateBits.map(word =>
    java.lang.Float.intBitsToFloat(word.toInt))

  def indices(level: Int): IndexedSeq[Int] = {
    val extent = Shapes(level)
    (0 until extent).map(index => index * 63 / (extent - 1))
  }

  val Operations: IndexedSeq[Operation] =
    (1 until Shapes.size).flatMap { level =>
      val coarse = indices(level - 1)
      val current = indices(level)
      coarse.zip(coarse.tail).flatMap { case (left, right) =>
        current.filter(index => index > left && index < right).map { middle =>
          val leftWeight = sub(coordinates(right), coordinates(middle))
          val rightWeight = sub(coordinates(middle), coordinates(left))
          val reciprocal = div(
            1.0F, sub(coordinates(right), coordinates(left)))
          Operation(
            level,
            AddressByOriginalIndex(middle),
            AddressByOriginalIndex(left),
            AddressByOriginalIndex(right),
            bits(leftWeight),
            bits(rightWeight),
            bits(reciprocal))
        }
      }
    }

  val StartByLevel: IndexedSeq[Int] = (0 until Shapes.size).map { level =>
    if (level == 0) 0 else Operations.indexWhere(_.level == level)
  }
  val LastByLevel: IndexedSeq[Int] = (0 until Shapes.size).map { level =>
    if (level == 0) 0 else Operations.lastIndexWhere(_.level == level)
  }

  require(Operations.size == 62,
    "the seven-level 64-position hierarchy must introduce 62 new nodes")
  require((1 until Shapes.size).forall(level =>
    StartByLevel(level) >= 0 && LastByLevel(level) >= StartByLevel(level)))
}

/**
  * Applies one exact MGARD 1.6.0 coordinate-aware prolongation level.
  *
  * The input and output are complete 64-value frames in MGARD shuffled order.
  * Only nodes introduced at the selected level are updated; all other values
  * pass through bit-exactly. The controller contributes the family-specific
  * hierarchy/address schedule and composes the generic separately-rounded
  * weighted interpolation primitive for each new node. Malformed frames abort
  * without producing a partial output, and every output beat is stall-stable.
  */
class MgardFp32ProlongationLevel64 extends Module {
  private object State extends ChiselEnum {
    val AwaitCommand, Load, Prepare, Submit, Wait, Output = Value
  }
  import State._
  import MgardFp32ProlongationSchedule64._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LevelCommand64))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val values = Reg(Vec(64, UInt(32.W)))
  private val stateReg = RegInit(AwaitCommand)
  private val levelReg = Reg(UInt(3.W))
  private val inputIndexReg = RegInit(0.U(6.W))
  private val outputIndexReg = RegInit(0.U(6.W))
  private val operationIndexReg = RegInit(0.U(6.W))
  private val interpolation =
    Module(new Binary32WeightedInterpolationAddRne)
  private val requestReg = Reg(chiselTypeOf(interpolation.io.in.bits))
  private val targetReg = Reg(UInt(6.W))

  private val targetAddresses = VecInit(
    Operations.map(_.targetAddress.U(6.W)))
  private val leftAddresses = VecInit(
    Operations.map(_.leftAddress.U(6.W)))
  private val rightAddresses = VecInit(
    Operations.map(_.rightAddress.U(6.W)))
  private val leftWeights = VecInit(
    Operations.map(_.leftWeightBits.U(32.W)))
  private val rightWeights = VecInit(
    Operations.map(_.rightWeightBits.U(32.W)))
  private val reciprocals = VecInit(
    Operations.map(_.reciprocalWidthBits.U(32.W)))
  private val starts = VecInit(StartByLevel.map(_.U(6.W)))
  private val lasts = VecInit(LastByLevel.map(_.U(6.W)))

  private val selectedTarget = targetAddresses(operationIndexReg)
  private val selectedLeft = leftAddresses(operationIndexReg)
  private val selectedRight = rightAddresses(operationIndexReg)

  private val commandValid = io.cfg.bits.level >= 1.U &&
    io.cfg.bits.level <= 6.U
  private val expectedFrameStart = inputIndexReg === 0.U
  private val expectedFrameEnd = inputIndexReg === 63.U
  private val sampleFinite = io.in.bits.samples(0)(30, 23) =/= 255.U
  private val inputShapeValid = io.in.bits.nSamples === 1.U &&
    io.in.bits.frameStart === expectedFrameStart &&
    io.in.bits.frameEnd === expectedFrameEnd && sampleFinite

  io.cfg.ready := stateReg === AwaitCommand
  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Output
  io.out.bits.samples(0) := values(outputIndexReg)
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputIndexReg === 0.U
  io.out.bits.frameEnd := outputIndexReg === 63.U

  private val commandError = io.cfg.fire && !commandValid
  private val frameError = io.in.fire && !inputShapeValid
  private val arithmeticError = stateReg === Wait &&
    interpolation.io.out.valid && !interpolation.io.out.bits.isValid
  io.error.valid := commandError || frameError || arithmeticError
  io.error.bits := Mux(
    arithmeticError, StreamStatus.ArithmeticOverflow,
    Mux(commandError, StreamStatus.UnsupportedConfig,
      StreamStatus.ProtocolViolation))

  interpolation.io.in.valid := stateReg === Submit
  interpolation.io.in.bits := requestReg
  interpolation.io.out.ready := stateReg === Wait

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
      values(inputIndexReg) := io.in.bits.samples(0)
      when(inputIndexReg === 63.U) {
        operationIndexReg := starts(levelReg)
        stateReg := Prepare
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
      }
    }
  }

  // Prefetch the statically scheduled operands into a request register before
  // invoking the generic arithmetic primitive. This extra control cycle is
  // algorithm-transparent: it changes neither IEEE-754 operation order nor
  // the serialized frame, and isolates schedule decode from the FP datapath.
  when(stateReg === Prepare) {
    targetReg := selectedTarget
    requestReg.targetBits := values(selectedTarget)
    requestReg.leftBits := values(selectedLeft)
    requestReg.rightBits := values(selectedRight)
    requestReg.leftWeightBits := leftWeights(operationIndexReg)
    requestReg.rightWeightBits := rightWeights(operationIndexReg)
    requestReg.reciprocalWidthBits := reciprocals(operationIndexReg)
    stateReg := Submit
  }

  when(stateReg === Submit && interpolation.io.in.ready) {
    stateReg := Wait
  }
  when(stateReg === Wait && interpolation.io.out.valid) {
    when(!interpolation.io.out.bits.isValid) {
      inputIndexReg := 0.U
      stateReg := AwaitCommand
    }.otherwise {
      values(targetReg) := interpolation.io.out.bits.storedBits
      when(operationIndexReg === lasts(levelReg)) {
        outputIndexReg := 0.U
        stateReg := Output
      }.otherwise {
        operationIndexReg := operationIndexReg + 1.U
        stateReg := Prepare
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

object EmitMgardFp32ProlongationLevel64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32ProlongationLevel64,
    Array("--target-dir", "build/mgard_fp32_prolongation_level64"))
}
