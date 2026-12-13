/*
 * ReMoZ | prediction | Binary32WeightedInterpolationAddRne
 *
 * - Input: in (Binary32WeightedInterpolationAddRneRequest).
 * - Output: out (Binary32WeightedInterpolationAddRneResult).
 */

package modularhwcomp.prediction

import chisel3._
import chisel3.util.{Decoupled, Enum}
import modularhwcomp.quantization.{
  Binary32AddSubRneIterative,
  Binary32MultiplyChoice
}

/** One ordered weighted-interpolation accumulation request. */
final class Binary32WeightedInterpolationAddRneRequest extends Bundle {
  val targetBits = UInt(32.W)
  val leftBits = UInt(32.W)
  val rightBits = UInt(32.W)
  val leftWeightBits = UInt(32.W)
  val rightWeightBits = UInt(32.W)
  val reciprocalWidthBits = UInt(32.W)
}

/** One checked, separately rounded interpolation result. */
final class Binary32WeightedInterpolationAddRneResult extends Bundle {
  val storedBits = UInt(32.W)
  val isValid = Bool()
  val exceptionFlags = UInt(5.W)
}

/**
  * Generic ordered IEEE-binary32 weighted interpolation update.
  *
  * The primitive evaluates exactly
  *
  *   target + ((left * leftWeight) + (right * rightWeight)) * reciprocalWidth
  *
  * with a binary32 nearest-even rounding point after each multiply and add;
  * the two independent first products may execute in parallel but are never
  * contracted into an FMA. This is the arithmetic kernel needed by MGARD's
  * coordinate-aware prolongation, but it contains no MGARD level, address, or
  * frame semantics and is therefore reusable by interpolation-based codecs.
  * One request is internally reserved, all arithmetic status is accumulated,
  * and the completed record remains stable under arbitrary backpressure.
  */
class Binary32WeightedInterpolationAddRne(multiplyChoice: Binary32MultiplyChoice) extends Module {
  def this() = this(Binary32MultiplyChoice.Iterative)
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new Binary32WeightedInterpolationAddRneRequest))
    val out = Decoupled(new Binary32WeightedInterpolationAddRneResult)
  })

  private val idle :: terms :: sum :: scale :: finish :: output :: Nil =
    Enum(6)
  private val stateReg = RegInit(idle)
  private val leftMul = Binary32MultiplyChoice.bind(multiplyChoice, "leftMul")
  private val rightMul = Binary32MultiplyChoice.bind(multiplyChoice, "rightMul")
  private val termAdd = Module(new Binary32AddSubRneIterative)
  private val scaleMul = Binary32MultiplyChoice.bind(multiplyChoice, "scaleMul")
  private val finalAdd = Module(new Binary32AddSubRneIterative)

  private val targetReg = Reg(UInt(32.W))
  private val reciprocalReg = Reg(UInt(32.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val resultReg = Reg(new Binary32WeightedInterpolationAddRneResult)

  private def finite(word: UInt): Bool = word(30, 23) =/= 255.U
  private def nonnegative(word: UInt): Bool =
    !word(31) && finite(word)
  private def positiveNonzero(word: UInt): Bool =
    nonnegative(word) && word(30, 0).orR

  private val inputAccepted =
    finite(io.in.bits.targetBits) &&
      finite(io.in.bits.leftBits) &&
      finite(io.in.bits.rightBits) &&
      nonnegative(io.in.bits.leftWeightBits) &&
      nonnegative(io.in.bits.rightWeightBits) &&
      positiveNonzero(io.in.bits.reciprocalWidthBits)
  private val launchReady = leftMul.io.in.ready && rightMul.io.in.ready

  io.in.ready := stateReg === idle && Mux(inputAccepted, launchReady, true.B)
  io.out.valid := stateReg === output
  io.out.bits := resultReg

  leftMul.io.in.valid := stateReg === idle && io.in.valid &&
    inputAccepted && rightMul.io.in.ready
  leftMul.io.in.bits.lhsBits := io.in.bits.leftBits
  leftMul.io.in.bits.rhsBits := io.in.bits.leftWeightBits
  rightMul.io.in.valid := stateReg === idle && io.in.valid &&
    inputAccepted && leftMul.io.in.ready
  rightMul.io.in.bits.lhsBits := io.in.bits.rightBits
  rightMul.io.in.bits.rhsBits := io.in.bits.rightWeightBits

  termAdd.io.in.valid := stateReg === terms && leftMul.io.out.valid &&
    rightMul.io.out.valid
  termAdd.io.in.bits.lhsBits := leftMul.io.out.bits.storedBits
  termAdd.io.in.bits.rhsBits := rightMul.io.out.bits.storedBits
  termAdd.io.in.bits.subtract := false.B
  leftMul.io.out.ready := stateReg === terms && rightMul.io.out.valid &&
    termAdd.io.in.ready
  rightMul.io.out.ready := stateReg === terms && leftMul.io.out.valid &&
    termAdd.io.in.ready

  scaleMul.io.in.valid := stateReg === sum && termAdd.io.out.valid
  scaleMul.io.in.bits.lhsBits := termAdd.io.out.bits.storedBits
  scaleMul.io.in.bits.rhsBits := reciprocalReg
  termAdd.io.out.ready := stateReg === sum && scaleMul.io.in.ready

  finalAdd.io.in.valid := stateReg === scale && scaleMul.io.out.valid
  finalAdd.io.in.bits.lhsBits := targetReg
  finalAdd.io.in.bits.rhsBits := scaleMul.io.out.bits.storedBits
  finalAdd.io.in.bits.subtract := false.B
  scaleMul.io.out.ready := stateReg === scale && finalAdd.io.in.ready
  finalAdd.io.out.ready := stateReg === finish

  when(stateReg === idle && io.in.fire) {
    when(inputAccepted) {
      targetReg := io.in.bits.targetBits
      reciprocalReg := io.in.bits.reciprocalWidthBits
      flagsReg := 0.U
      stateReg := terms
    }.otherwise {
      resultReg.storedBits := 0.U
      resultReg.isValid := false.B
      resultReg.exceptionFlags := 0.U
      stateReg := output
    }
  }

  when(stateReg === terms && termAdd.io.in.fire) {
    flagsReg := leftMul.io.out.bits.exceptionFlags |
      rightMul.io.out.bits.exceptionFlags
    stateReg := sum
  }
  when(stateReg === sum && scaleMul.io.in.fire) {
    flagsReg := flagsReg | termAdd.io.out.bits.exceptionFlags
    stateReg := scale
  }
  when(stateReg === scale && finalAdd.io.in.fire) {
    flagsReg := flagsReg | scaleMul.io.out.bits.exceptionFlags
    stateReg := finish
  }
  when(stateReg === finish && finalAdd.io.out.fire) {
    val allFlags = flagsReg | finalAdd.io.out.bits.exceptionFlags
    val resultFinite = finite(finalAdd.io.out.bits.storedBits)
    val resultValid = !allFlags(4, 2).orR && resultFinite
    resultReg.storedBits := Mux(
      resultValid, finalAdd.io.out.bits.storedBits, 0.U)
    resultReg.isValid := resultValid
    resultReg.exceptionFlags := allFlags
    stateReg := output
  }
  when(stateReg === output && io.out.fire) {
    stateReg := idle
  }
}

object EmitBinary32WeightedInterpolationAddRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32WeightedInterpolationAddRne,
    Array("--target-dir", "build/binary32_weighted_interpolation_add_rne"))
}
