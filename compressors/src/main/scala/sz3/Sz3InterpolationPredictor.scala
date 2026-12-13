/*
 * ReMoZ | sz3 | Sz3InterpolationPredictor
 *
 * - Input: in (Sz3InterpolationOperands).
 * - Outputs: out (Sz3PredictionSample), error (StreamStatus).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Exact signed-int32 arithmetic for the bounded SZ3 interpolation visits.
  *
  * The local `interp_id == 0` formulas are zero, left-copy, `(a + b) / 2`,
  * and `(-a + 3*b) / 2`. Both divisions truncate toward zero, including odd
  * negative numerators. Arithmetic is widened first so the average does not
  * inherit the reference C++ signed-add overflow. An extrapolated prediction
  * outside signed int32 is consumed and reported instead of being wrapped.
  *
  * This stage is stateless and fully stallable. Visit addresses remain attached
  * to the upstream operand record; this output is the reusable arithmetic atom
  * accepted by both the quantizer and the inverse stream joiner.
  */
class Sz3InterpolationPredictor(val maxSamples: Int = 64) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096,
    "Sz3InterpolationPredictor supports bounded anchor-free frames of 2..4096 entries")

  private val wideBits = 38

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new Sz3InterpolationOperands(maxSamples)))
    val out   = Decoupled(new Sz3PredictionSample)
    val error = Valid(StreamStatus())
  })

  val firstWide  = io.in.bits.firstValue.asSInt.pad(wideBits)
  val secondWide = io.in.bits.secondValue.asSInt.pad(wideBits)

  val linearNumerator = Wire(SInt(wideBits.W))
  linearNumerator := firstWide + secondWide

  val extrapolateNumerator = Wire(SInt(wideBits.W))
  extrapolateNumerator := (secondWide << 1) + secondWide - firstWide

  /** Chisel signed right shift floors; add one for negative odd numerators. */
  def halfTowardZero(value: SInt): SInt = {
    val floorHalf = value >> 1
    val result = Wire(SInt(wideBits.W))
    result := Mux(
      value < 0.S && value.asUInt(0),
      floorHalf + 1.S,
      floorHalf
    )
    result
  }

  val linearPrediction = halfTowardZero(linearNumerator)
  val extrapolatedPrediction = halfTowardZero(extrapolateNumerator)

  val selectedPrediction = WireDefault(0.S(wideBits.W))
  switch(io.in.bits.visit.kind) {
    is(Sz3InterpolationKind.Zero) {
      selectedPrediction := 0.S
    }
    is(Sz3InterpolationKind.Linear) {
      selectedPrediction := linearPrediction
    }
    is(Sz3InterpolationKind.CopyLeft) {
      selectedPrediction := firstWide
    }
    is(Sz3InterpolationKind.LinearExtrapolate) {
      selectedPrediction := extrapolatedPrediction
    }
  }

  val zeroVisit = io.in.bits.visit.kind === Sz3InterpolationKind.Zero
  val copyVisit = io.in.bits.visit.kind === Sz3InterpolationKind.CopyLeft
  val zeroCanonical =
    io.in.bits.visit.visitOrdinal === 0.U &&
    io.in.bits.visit.currentIndex === 0.U &&
    io.in.bits.visit.firstIndex === 0.U &&
    io.in.bits.visit.secondIndex === 0.U &&
    io.in.bits.visit.level === 0.U &&
    io.in.bits.visit.stride === 0.U &&
    io.in.bits.visit.frameStart &&
    io.in.bits.firstValue === 0.U &&
    io.in.bits.secondValue === 0.U
  val copyCanonical =
    io.in.bits.visit.secondIndex === 0.U &&
    io.in.bits.secondValue === 0.U
  val malformed =
    (zeroVisit && !zeroCanonical) ||
    (copyVisit && !copyCanonical)

  val minimumInt32 = (-(BigInt(1) << 31)).S(wideBits.W)
  val maximumInt32 = ((BigInt(1) << 31) - 1).S(wideBits.W)
  val overflow =
    selectedPrediction < minimumInt32 ||
    selectedPrediction > maximumInt32
  val fault = malformed || overflow

  io.out.valid := io.in.valid && !fault
  io.in.ready := Mux(fault, true.B, io.out.ready)
  io.out.bits.originalValue := io.in.bits.originalValue
  io.out.bits.predictedValue :=
    selectedPrediction(Sz3IntConstants.SampleBits - 1, 0).asUInt
  io.out.bits.frameStart := io.in.bits.visit.frameStart
  io.out.bits.frameEnd   := io.in.bits.visit.frameEnd

  io.error.valid := io.in.valid && fault
  io.error.bits := Mux(
    malformed,
    StreamStatus.ProtocolViolation,
    StreamStatus.ArithmeticOverflow
  )
}

/** Emits the 64-sample SZ3 interpolation arithmetic baseline. */
object EmitSz3InterpolationPredictor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3InterpolationPredictor(64),
    Array("--target-dir", "build/sz3_interpolation_predictor")
  )
}
