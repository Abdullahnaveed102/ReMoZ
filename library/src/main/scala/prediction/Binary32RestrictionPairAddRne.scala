/*
 * ReMoZ | prediction | Binary32RestrictionPairAddRne
 *
 * - Input: in (Binary32RestrictionPairAddRneRequest).
 * - Output: out (Binary32RestrictionPairAddRneResult).
 */

package modularhwcomp.prediction

import chisel3._
import chisel3.util.{Decoupled, Enum}
import modularhwcomp.quantization.{Binary32AddSubRneIterative, Binary32MultiplyChoice}

/** One fine value and the two coarse accumulators it updates. */
final class Binary32RestrictionPairAddRneRequest extends Bundle {
  val middleBits = UInt(32.W)
  val leftAccumulatorBits = UInt(32.W)
  val rightAccumulatorBits = UInt(32.W)
  val leftWeightBits = UInt(32.W)
  val rightWeightBits = UInt(32.W)
  val reciprocalWidthBits = UInt(32.W)
}

/** Separately rounded left/right accumulator updates and combined status. */
final class Binary32RestrictionPairAddRneResult extends Bundle {
  val leftBits = UInt(32.W)
  val rightBits = UInt(32.W)
  val isValid = Bool()
  val exceptionFlags = UInt(5.W)
}

/**
  * Generic ordered binary32 restriction contribution.
  *
  * It evaluates, without FMA contraction,
  *
  *   left  + ((middle * leftWeight)  * reciprocalWidth)
  *   right + ((middle * rightWeight) * reciprocalWidth)
  *
  * with a nearest-even binary32 rounding point after every multiplication and
  * addition. One multiplier and one adder are time-shared to keep the generic
  * primitive small; this changes latency, not arithmetic semantics. The
  * operation is useful for MGARD restriction and other coordinate-weighted
  * scatter/accumulation stages, but contains no hierarchy or codec policy.
  */
class Binary32RestrictionPairAddRne(multiplyChoice: Binary32MultiplyChoice) extends Module {
  def this() = this(Binary32MultiplyChoice.Iterative)
  private object State extends ChiselEnum {
    val Idle,
        WaitLeftWeight, SubmitLeftScale, WaitLeftScale,
        SubmitLeftAdd, WaitLeftAdd,
        SubmitRightWeight, WaitRightWeight,
        SubmitRightScale, WaitRightScale,
        SubmitRightAdd, WaitRightAdd,
        Output = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32RestrictionPairAddRneRequest))
    val out = Decoupled(new Binary32RestrictionPairAddRneResult)
  })

  private val stateReg = RegInit(Idle)
  private val multiply = Binary32MultiplyChoice.bind(multiplyChoice, "multiply")
  private val add = Module(new Binary32AddSubRneIterative)
  private val requestReg = Reg(new Binary32RestrictionPairAddRneRequest)
  private val temporaryReg = Reg(UInt(32.W))
  private val leftResultReg = Reg(UInt(32.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val resultReg = Reg(new Binary32RestrictionPairAddRneResult)

  private def finite(word: UInt): Bool = word(30, 23) =/= 255.U
  private def nonnegative(word: UInt): Bool = !word(31) && finite(word)
  private def positiveNonzero(word: UInt): Bool =
    nonnegative(word) && word(30, 0).orR

  private val inputAccepted =
    finite(io.in.bits.middleBits) &&
      finite(io.in.bits.leftAccumulatorBits) &&
      finite(io.in.bits.rightAccumulatorBits) &&
      nonnegative(io.in.bits.leftWeightBits) &&
      nonnegative(io.in.bits.rightWeightBits) &&
      positiveNonzero(io.in.bits.reciprocalWidthBits)

  io.in.ready := stateReg === Idle &&
    Mux(inputAccepted, multiply.io.in.ready, true.B)
  io.out.valid := stateReg === Output
  io.out.bits := resultReg

  private val submitLeftWeight = stateReg === Idle && io.in.valid &&
    inputAccepted
  private val submitLeftScale = stateReg === SubmitLeftScale
  private val submitRightWeight = stateReg === SubmitRightWeight
  private val submitRightScale = stateReg === SubmitRightScale
  multiply.io.in.valid := submitLeftWeight || submitLeftScale ||
    submitRightWeight || submitRightScale
  multiply.io.in.bits.lhsBits := Mux(
    submitLeftWeight, io.in.bits.middleBits,
    Mux(submitRightWeight, requestReg.middleBits, temporaryReg))
  multiply.io.in.bits.rhsBits := Mux(
    submitLeftWeight, io.in.bits.leftWeightBits,
    Mux(submitRightWeight, requestReg.rightWeightBits,
      requestReg.reciprocalWidthBits))
  multiply.io.out.ready := stateReg === WaitLeftWeight ||
    stateReg === WaitLeftScale || stateReg === WaitRightWeight ||
    stateReg === WaitRightScale

  private val submitLeftAdd = stateReg === SubmitLeftAdd
  private val submitRightAdd = stateReg === SubmitRightAdd
  add.io.in.valid := submitLeftAdd || submitRightAdd
  add.io.in.bits.lhsBits := Mux(
    submitLeftAdd, requestReg.leftAccumulatorBits,
    requestReg.rightAccumulatorBits)
  add.io.in.bits.rhsBits := temporaryReg
  add.io.in.bits.subtract := false.B
  add.io.out.ready := stateReg === WaitLeftAdd || stateReg === WaitRightAdd

  when(stateReg === Idle && io.in.fire) {
    when(inputAccepted) {
      requestReg := io.in.bits
      flagsReg := 0.U
      stateReg := WaitLeftWeight
    }.otherwise {
      resultReg.leftBits := 0.U
      resultReg.rightBits := 0.U
      resultReg.isValid := false.B
      resultReg.exceptionFlags := 0.U
      stateReg := Output
    }
  }

  when(stateReg === WaitLeftWeight && multiply.io.out.fire) {
    temporaryReg := multiply.io.out.bits.storedBits
    flagsReg := multiply.io.out.bits.exceptionFlags
    stateReg := SubmitLeftScale
  }
  when(stateReg === SubmitLeftScale && multiply.io.in.fire) {
    stateReg := WaitLeftScale
  }
  when(stateReg === WaitLeftScale && multiply.io.out.fire) {
    temporaryReg := multiply.io.out.bits.storedBits
    flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
    stateReg := SubmitLeftAdd
  }
  when(stateReg === SubmitLeftAdd && add.io.in.fire) {
    stateReg := WaitLeftAdd
  }
  when(stateReg === WaitLeftAdd && add.io.out.fire) {
    leftResultReg := add.io.out.bits.storedBits
    flagsReg := flagsReg | add.io.out.bits.exceptionFlags
    stateReg := SubmitRightWeight
  }
  when(stateReg === SubmitRightWeight && multiply.io.in.fire) {
    stateReg := WaitRightWeight
  }
  when(stateReg === WaitRightWeight && multiply.io.out.fire) {
    temporaryReg := multiply.io.out.bits.storedBits
    flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
    stateReg := SubmitRightScale
  }
  when(stateReg === SubmitRightScale && multiply.io.in.fire) {
    stateReg := WaitRightScale
  }
  when(stateReg === WaitRightScale && multiply.io.out.fire) {
    temporaryReg := multiply.io.out.bits.storedBits
    flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
    stateReg := SubmitRightAdd
  }
  when(stateReg === SubmitRightAdd && add.io.in.fire) {
    stateReg := WaitRightAdd
  }
  when(stateReg === WaitRightAdd && add.io.out.fire) {
    val allFlags = flagsReg | add.io.out.bits.exceptionFlags
    val leftFinite = finite(leftResultReg)
    val rightFinite = finite(add.io.out.bits.storedBits)
    val valid = !allFlags(4, 2).orR && leftFinite && rightFinite
    resultReg.leftBits := Mux(valid, leftResultReg, 0.U)
    resultReg.rightBits := Mux(valid, add.io.out.bits.storedBits, 0.U)
    resultReg.isValid := valid
    resultReg.exceptionFlags := allFlags
    stateReg := Output
  }
  when(stateReg === Output && io.out.fire) {
    stateReg := Idle
  }
}

object EmitBinary32RestrictionPairAddRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32RestrictionPairAddRne,
    Array("--target-dir", "build/binary32_restriction_pair_add_rne"))
}
