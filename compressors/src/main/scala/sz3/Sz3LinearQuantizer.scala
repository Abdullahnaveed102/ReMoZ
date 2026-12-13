/*
 * ReMoZ | sz3 | Sz3LinearQuantizer
 *
 * - Inputs: cfg (Sz3IntQuantizerConfig), in (Sz3PredictionSample).
 * - Output: out (Sz3QuantizedSample).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * SZ3 signed-int32 linear quantizer with immediate reconstruction feedback.
  *
  * This implements the integer-safe subset of the local reference's
  * `LinearQuantizer`: positive integral absolute-error bounds, 65,536 bins,
  * and radius 32,768. All arithmetic is widened before subtraction and
  * reconstruction. A displacement that is outside the quantizer range, would
  * overflow int32, or would violate the error bound is represented canonically
  * as index zero plus the original unpredictable value.
  *
  * The combinational divider is an intentionally unoptimized first baseline;
  * later implementations may replace it without changing this transaction.
  */
class Sz3LinearQuantizer extends Module {
  private val wideBits = 66

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3IntQuantizerConfig))
    val in  = Flipped(Decoupled(new Sz3PredictionSample))
    val out = Decoupled(new Sz3QuantizedSample)
  })

  val configuredReg = RegInit(false.B)
  val frameOpenReg  = RegInit(false.B)
  val frameIdReg    = RegInit(0.U(16.W))
  // One prevents a disabled combinational divide-by-zero.
  val errorBoundReg = RegInit(1.U(32.W))

  val originalWide  = io.in.bits.originalValue.asSInt.pad(wideBits)
  val predictedWide = io.in.bits.predictedValue.asSInt.pad(wideBits)
  val difference    = originalWide - predictedWide
  val negative      = difference < 0.S
  val absDifference = Mux(negative, (-difference).asUInt, difference.asUInt)

  // The reference first adds one, then halves the quotient.
  val rawIndex  = (absDifference / errorBoundReg) + 1.U
  val inRange   = rawIndex < (2 * Sz3IntConstants.QuantRadius).U
  val halfIndex = (rawIndex >> 1)(Sz3IntConstants.QuantIndexBits - 1, 0)

  val displacementMagnitude = (halfIndex * errorBoundReg) << 1
  val signedMagnitude =
    Cat(0.U(1.W), displacementMagnitude).asSInt.pad(wideBits)
  val signedDisplacement = Mux(negative, -signedMagnitude, signedMagnitude)
  val candidate          = predictedWide + signedDisplacement

  val minimumInt32 = (-(BigInt(1) << 31)).S(wideBits.W)
  val maximumInt32 = ((BigInt(1) << 31) - 1).S(wideBits.W)
  val candidateFits = candidate >= minimumInt32 && candidate <= maximumInt32

  val reconstructionError = candidate - originalWide
  val absReconstructionError = Mux(
    reconstructionError < 0.S,
    (-reconstructionError).asUInt,
    reconstructionError.asUInt
  )
  val respectsBound = absReconstructionError <= errorBoundReg
  val predictable   = inRange && candidateFits && respectsBound

  val positiveIndex =
    Sz3IntConstants.QuantRadius.U(17.W) + halfIndex
  val negativeIndex =
    Sz3IntConstants.QuantRadius.U(17.W) - halfIndex
  val shiftedIndex = Mux(negative, negativeIndex, positiveIndex)

  io.cfg.ready := !configuredReg
  io.out.valid := configuredReg && io.in.valid
  io.in.ready  := configuredReg && io.out.ready

  io.out.bits.quantIndex := Mux(
    predictable,
    shiftedIndex(Sz3IntConstants.QuantIndexBits - 1, 0),
    0.U
  )
  io.out.bits.reconstructedValue := Mux(
    predictable,
    candidate(Sz3IntConstants.SampleBits - 1, 0).asUInt,
    io.in.bits.originalValue
  )
  io.out.bits.unpredictable := !predictable
  io.out.bits.unpredictableValue :=
    Mux(predictable, 0.U, io.in.bits.originalValue)
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd

  when(io.cfg.fire) {
    assert(io.cfg.bits.absErrorBound =/= 0.U,
      "Sz3LinearQuantizer: absErrorBound must be positive")
    configuredReg := true.B
    frameOpenReg  := false.B
    frameIdReg    := io.cfg.bits.frameId
    errorBoundReg := io.cfg.bits.absErrorBound
  }

  when(io.in.fire) {
    assert(io.in.bits.frameStart === !frameOpenReg,
      "Sz3LinearQuantizer: frameStart must mark exactly the first sample")

    when(io.in.bits.frameEnd) {
      configuredReg := false.B
      frameOpenReg  := false.B
      frameIdReg    := 0.U
      errorBoundReg := 1.U
    }.otherwise {
      frameOpenReg := true.B
    }
  }
}

/** Emits the first SZ3 integer feedback-quantizer RTL baseline. */
object EmitSz3LinearQuantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3LinearQuantizer,
    Array("--target-dir", "build/sz3_linear_quantizer")
  )
}
