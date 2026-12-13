/*
 * ReMoZ | sz3 | Sz3LinearQuantizerIterative
 *
 * - Inputs: cfg (Sz3IntQuantizerConfig), in (Sz3PredictionSample).
 * - Output: out (Sz3QuantizedSample).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._
import modularhwcomp.quantization.IterativeUnsignedDivider

/**
  * Timing-oriented exact replacement for [[Sz3LinearQuantizer]].
  *
  * The original-to-prediction magnitude is at most 2^32-1 for signed-int32
  * samples, so a reusable 32-bit restoring divider computes the same floor
  * quotient exactly in 32 compare/subtract steps. The quotient is then
  * converted into the original SZ3 index, reconstruction, and unpredictable
  * decision before a registered result is exposed.
  *
  * One transaction remains reserved through division and result retirement.
  * This is fully stallable and fits the traversal's existing one-visit feedback
  * schedule, trading latency for a much shorter combinational critical path.
  */
class Sz3LinearQuantizerIterative extends Module {
  private val wideBits = 66
  private val magnitudeBits =
    Sz3IntConstants.QuantIndexBits + Sz3IntConstants.SampleBits + 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3IntQuantizerConfig))
    val in = Flipped(Decoupled(new Sz3PredictionSample))
    val out = Decoupled(new Sz3QuantizedSample)
  })

  val divider = Module(new IterativeUnsignedDivider(32))

  val configuredReg = RegInit(false.B)
  val frameOpenReg = RegInit(false.B)
  val inputClosedReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val errorBoundReg = RegInit(1.U(32.W))

  val originalReg = Reg(UInt(Sz3IntConstants.SampleBits.W))
  val predictedReg = Reg(UInt(Sz3IntConstants.SampleBits.W))
  val negativeReg = Reg(Bool())
  val frameStartReg = Reg(Bool())
  val frameEndReg = Reg(Bool())

  val divisionValidReg = RegInit(false.B)
  val divisionReg = Reg(new Bundle {
    val inRange = Bool()
    val halfIndex = UInt(Sz3IntConstants.QuantIndexBits.W)
    val quantIndex = UInt(Sz3IntConstants.QuantIndexBits.W)
    val originalValue = UInt(Sz3IntConstants.SampleBits.W)
    val predictedValue = UInt(Sz3IntConstants.SampleBits.W)
    val negative = Bool()
    val frameStart = Bool()
    val frameEnd = Bool()
  })

  val productValidReg = RegInit(false.B)
  val productReg = Reg(new Bundle {
    val inRange = Bool()
    val quantIndex = UInt(Sz3IntConstants.QuantIndexBits.W)
    val displacementMagnitude = UInt(magnitudeBits.W)
    val originalValue = UInt(Sz3IntConstants.SampleBits.W)
    val predictedValue = UInt(Sz3IntConstants.SampleBits.W)
    val negative = Bool()
    val frameStart = Bool()
    val frameEnd = Bool()
  })

  val candidateValidReg = RegInit(false.B)
  val candidateReg = Reg(new Bundle {
    val inRange = Bool()
    val quantIndex = UInt(Sz3IntConstants.QuantIndexBits.W)
    val candidate = SInt(wideBits.W)
    val candidateFits = Bool()
    val originalValue = UInt(Sz3IntConstants.SampleBits.W)
    val frameStart = Bool()
    val frameEnd = Bool()
  })

  val resultValidReg = RegInit(false.B)
  val resultReg = Reg(new Sz3QuantizedSample)

  val originalWide =
    io.in.bits.originalValue.asSInt.pad(Sz3IntConstants.SampleBits + 1)
  val predictedWide =
    io.in.bits.predictedValue.asSInt.pad(Sz3IntConstants.SampleBits + 1)
  val difference = originalWide - predictedWide
  val negative = difference < 0.S
  val absDifference = Mux(
    negative,
    (-difference).asUInt,
    difference.asUInt
  )

  val resultRetires = resultValidReg && io.out.ready
  val canAccept =
    configuredReg && !inputClosedReg && divider.io.in.ready &&
      !divisionValidReg && !productValidReg && !candidateValidReg &&
      (!resultValidReg || resultRetires)

  io.in.ready := canAccept
  divider.io.in.valid := io.in.valid && canAccept
  // Signed-int32 subtraction has an exact unsigned magnitude of at most
  // 0xffff_ffff, so no information is lost at this reusable divider boundary.
  divider.io.in.bits.dividend := absDifference(31, 0)
  divider.io.in.bits.divisor := errorBoundReg
  divider.io.out.ready := !divisionValidReg

  io.out.valid := resultValidReg
  io.out.bits := resultReg

  io.cfg.ready :=
    !configuredReg && !divisionValidReg && !productValidReg &&
      !candidateValidReg && !resultValidReg && divider.io.in.ready

  when(io.cfg.fire) {
    assert(
      io.cfg.bits.absErrorBound =/= 0.U,
      "Sz3LinearQuantizerIterative: absErrorBound must be positive"
    )
    configuredReg := true.B
    frameOpenReg := false.B
    inputClosedReg := false.B
    frameIdReg := io.cfg.bits.frameId
    errorBoundReg := io.cfg.bits.absErrorBound
  }

  when(resultRetires) {
    resultValidReg := false.B
    when(resultReg.frameEnd) {
      configuredReg := false.B
      frameOpenReg := false.B
      inputClosedReg := false.B
      frameIdReg := 0.U
      errorBoundReg := 1.U
    }
  }

  when(io.in.fire) {
    assert(
      io.in.bits.frameStart === !frameOpenReg,
      "Sz3LinearQuantizerIterative: frameStart must mark exactly the first sample"
    )

    originalReg := io.in.bits.originalValue
    predictedReg := io.in.bits.predictedValue
    negativeReg := negative
    frameStartReg := io.in.bits.frameStart
    frameEndReg := io.in.bits.frameEnd

    when(io.in.bits.frameEnd) {
      frameOpenReg := false.B
      inputClosedReg := true.B
    }.otherwise {
      frameOpenReg := true.B
    }
  }

  // The divider result first enters a product register. This isolates the
  // variable multiply from reconstruction, range checks, and result capture.
  val rawIndex =
    Cat(0.U(1.W), divider.io.out.bits.quotient) + 1.U
  val inRange = rawIndex < (2 * Sz3IntConstants.QuantRadius).U
  val halfIndex =
    (rawIndex >> 1)(Sz3IntConstants.QuantIndexBits - 1, 0)
  val positiveIndex =
    Sz3IntConstants.QuantRadius.U(17.W) + halfIndex
  val negativeIndex =
    Sz3IntConstants.QuantRadius.U(17.W) - halfIndex
  val shiftedIndex = Mux(negativeReg, negativeIndex, positiveIndex)

  when(divider.io.out.fire) {
    divisionValidReg := true.B
    divisionReg.inRange := inRange
    divisionReg.halfIndex := halfIndex
    divisionReg.quantIndex :=
      shiftedIndex(Sz3IntConstants.QuantIndexBits - 1, 0)
    divisionReg.originalValue := originalReg
    divisionReg.predictedValue := predictedReg
    divisionReg.negative := negativeReg
    divisionReg.frameStart := frameStartReg
    divisionReg.frameEnd := frameEndReg
  }

  // A separate decoded-division register removes raw-index selection from the
  // multiplier input path seen in the 400 MHz post-route report.
  when(divisionValidReg && !productValidReg) {
    divisionValidReg := false.B
    productValidReg := true.B
    productReg.inRange := divisionReg.inRange
    productReg.quantIndex := divisionReg.quantIndex
    productReg.displacementMagnitude :=
      (divisionReg.halfIndex * errorBoundReg) << 1
    productReg.originalValue := divisionReg.originalValue
    productReg.predictedValue := divisionReg.predictedValue
    productReg.negative := divisionReg.negative
    productReg.frameStart := divisionReg.frameStart
    productReg.frameEnd := divisionReg.frameEnd
  }

  // Stage two applies the product sign, reconstructs the candidate, and
  // registers its int32-range decision. The following stage independently
  // validates the absolute reconstruction error.
  val signedMagnitude =
    Cat(0.U(1.W), productReg.displacementMagnitude).asSInt.pad(wideBits)
  val signedDisplacement =
    Mux(productReg.negative, -signedMagnitude, signedMagnitude)
  val storedPrediction =
    productReg.predictedValue.asSInt.pad(wideBits)
  val candidate = storedPrediction + signedDisplacement

  val minimumInt32 = (-(BigInt(1) << 31)).S(wideBits.W)
  val maximumInt32 = ((BigInt(1) << 31) - 1).S(wideBits.W)
  val candidateFits =
    candidate >= minimumInt32 && candidate <= maximumInt32

  when(productValidReg && !candidateValidReg) {
    productValidReg := false.B
    candidateValidReg := true.B
    candidateReg.inRange := productReg.inRange
    candidateReg.quantIndex := productReg.quantIndex
    candidateReg.candidate := candidate
    candidateReg.candidateFits := candidateFits
    candidateReg.originalValue := productReg.originalValue
    candidateReg.frameStart := productReg.frameStart
    candidateReg.frameEnd := productReg.frameEnd
  }

  val storedOriginal =
    candidateReg.originalValue.asSInt.pad(wideBits)
  val reconstructionError =
    candidateReg.candidate - storedOriginal
  val absReconstructionError = Mux(
    reconstructionError < 0.S,
    (-reconstructionError).asUInt,
    reconstructionError.asUInt
  )
  val respectsBound = absReconstructionError <= errorBoundReg
  val predictable =
    candidateReg.inRange && candidateReg.candidateFits && respectsBound

  when(candidateValidReg && !resultValidReg) {
    candidateValidReg := false.B
    resultValidReg := true.B
    resultReg.quantIndex :=
      Mux(predictable, candidateReg.quantIndex, 0.U)
    resultReg.reconstructedValue := Mux(
      predictable,
      candidateReg.candidate(
        Sz3IntConstants.SampleBits - 1, 0
      ).asUInt,
      candidateReg.originalValue
    )
    resultReg.unpredictable := !predictable
    resultReg.unpredictableValue :=
      Mux(predictable, 0.U, candidateReg.originalValue)
    resultReg.frameStart := candidateReg.frameStart
    resultReg.frameEnd := candidateReg.frameEnd
  }

  // A zero divisor is impossible after the checked configuration handshake.
  assert(!divider.io.error.valid)
}

/**
  * Elaboration-time selector used by composed traversal recipes.
  *
  * Both implementations expose the same transaction contract; the choice
  * changes only latency, initiation interval, area, and timing.
  */
class Sz3LinearQuantizerSelectable(
    val useIterativeDivider: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3IntQuantizerConfig))
    val in = Flipped(Decoupled(new Sz3PredictionSample))
    val out = Decoupled(new Sz3QuantizedSample)
  })

  if (useIterativeDivider) {
    val implementation = Module(new Sz3LinearQuantizerIterative)
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
  } else {
    val implementation = Module(new Sz3LinearQuantizer)
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
  }
}

/** Emits the exact iterative-divider SZ3 quantizer candidate. */
object EmitSz3LinearQuantizerIterative extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3LinearQuantizerIterative,
    Array("--target-dir", "build/sz3_linear_quantizer_iterative")
  )
}
