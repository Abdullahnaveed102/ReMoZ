/*
 * ReMoZ | peh | PredictiveEscapeMapper
 *
 * PEH1's bounded previous-reconstructed prediction and escape mapper.
 * - Definitions: PredictiveEscapeMapperIO, PredictiveEscapeMapperBase,
 *   EmitPredictiveEscapeMapperUInt16.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Shared streaming contract for alternative PEH1 mapper microarchitectures. */
class PredictiveEscapeMapperIO(
    val sampleBits: Int,
    val maxFrameSamples: Int
) extends Bundle {
  val config = Flipped(Decoupled(
    new PredictiveEscapeConfig(maxFrameSamples, sampleBits)))
  val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
  val out = Decoupled(new DenseSideAtom(7, sampleBits))
  val error = Valid(StreamStatus())
  val busy = Output(Bool())
}

/** Common typed base used when a pipeline selects a mapper at elaboration. */
abstract class PredictiveEscapeMapperBase(
    val sampleBits: Int,
    val signedData: Boolean,
    val maxFrameSamples: Int
) extends Module {
  val io = IO(new PredictiveEscapeMapperIO(sampleBits, maxFrameSamples))
}

/**
  * PEH1's bounded previous-reconstructed prediction and escape mapper.
  *
  * Restart positions are exact anchors. At every other position, the module
  * symmetrically rounds `original - previousReconstructed` by `D = 2E + 1`.
  * Residual indices in [-63, 63] become dense codes 1..127; every other case
  * becomes code zero with the exact original value in the ordered side stream.
  * Feedback changes only when the output transaction commits, so arbitrary
  * backpressure cannot create prediction drift.
  *
  * This first semantic implementation uses exact runtime division. A later
  * timing pass may replace that arithmetic microarchitecture without changing
  * the visible code, escape, restart, or error-bound contract.
  */
class PredictiveEscapeMapper(
    override val sampleBits: Int = 16,
    override val signedData: Boolean = false,
    override val maxFrameSamples: Int = 4096
) extends PredictiveEscapeMapperBase(
      sampleBits,
      signedData,
      maxFrameSamples
    ) {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)

  private val countBits = log2Ceil(maxFrameSamples + 1)
  private val mathBits = 70
  private val maxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val activeReg = RegInit(false.B)
  val sampleCountReg = RegInit(0.U(countBits.W))
  val sampleIndexReg = RegInit(0.U(countBits.W))
  val errorBoundReg = RegInit(0.U(32.W))
  val restartIntervalReg = RegInit(0.U(countBits.W))
  val restartCountdownReg = RegInit(0.U(countBits.W))
  val previousReconstructedReg = RegInit(0.U(sampleBits.W))

  val configMalformed =
    io.config.bits.sampleCount === 0.U ||
    io.config.bits.sampleCount > maxFrameSamples.U ||
    io.config.bits.errorBound === 0.U ||
    io.config.bits.errorBound > maxError.U(32.W) ||
    io.config.bits.restartInterval === 0.U ||
    io.config.bits.restartInterval > io.config.bits.sampleCount

  io.config.ready := !activeReg
  io.busy := activeReg

  when(io.config.fire && !configMalformed) {
    activeReg := true.B
    sampleCountReg := io.config.bits.sampleCount
    sampleIndexReg := 0.U
    errorBoundReg := io.config.bits.errorBound
    restartIntervalReg := io.config.bits.restartInterval
    restartCountdownReg := 0.U
    previousReconstructedReg := 0.U
  }

  val isFirst = sampleIndexReg === 0.U
  val isLast = sampleIndexReg === sampleCountReg - 1.U
  val inputMalformed = activeReg && io.in.valid && (
    io.in.bits.nSamples =/= 1.U ||
    io.in.bits.frameStart =/= isFirst ||
    io.in.bits.frameEnd =/= isLast)

  val originalMath = Wire(SInt(mathBits.W))
  val predictionMath = Wire(SInt(mathBits.W))
  if (signedData) {
    originalMath := io.in.bits.samples(0).asSInt
    predictionMath := previousReconstructedReg.asSInt
  } else {
    originalMath := Cat(0.U((mathBits - sampleBits).W),
      io.in.bits.samples(0)).asSInt
    predictionMath := Cat(0.U((mathBits - sampleBits).W),
      previousReconstructedReg).asSInt
  }

  val residual = Wire(SInt((mathBits + 1).W))
  residual := originalMath - predictionMath
  val residualNegative = residual < 0.S
  val residualMagnitude = Wire(UInt((mathBits + 1).W))
  residualMagnitude := Mux(
    residualNegative,
    (-residual).asUInt,
    residual.asUInt
  )

  val errorWide = Wire(UInt((mathBits + 1).W))
  errorWide := errorBoundReg
  val stepWide = Wire(UInt((mathBits + 1).W))
  stepWide := (errorWide << 1) + 1.U
  val numerator = Wire(UInt((mathBits + 2).W))
  numerator := residualMagnitude + errorWide
  val divisor = Wire(UInt((mathBits + 2).W))
  divisor := stepWide
  val quotientMagnitude = numerator / divisor
  val quotientFits = quotientMagnitude <= 63.U
  val smallQuotient = quotientMagnitude(5, 0)

  val deltaMagnitude = Wire(UInt((mathBits + 2).W))
  deltaMagnitude := smallQuotient * stepWide
  val deltaSigned = Cat(0.U(1.W), deltaMagnitude).asSInt
  val candidate = Wire(SInt((mathBits + 3).W))
  candidate := Mux(
    residualNegative,
    predictionMath - deltaSigned,
    predictionMath + deltaSigned
  )

  val domainMinimum =
    if (signedData) -(BigInt(1) << (sampleBits - 1)) else BigInt(0)
  val domainMaximum =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1
  val candidateInDomain =
    candidate >= domainMinimum.S((mathBits + 3).W) &&
    candidate <= domainMaximum.S((mathBits + 3).W)

  val candidateError = Wire(UInt((mathBits + 4).W))
  val originalForError = Wire(SInt((mathBits + 3).W))
  originalForError := originalMath
  val errorDifference = Wire(SInt((mathBits + 4).W))
  errorDifference := originalForError - candidate
  candidateError := Mux(
    errorDifference < 0.S,
    (-errorDifference).asUInt,
    errorDifference.asUInt
  )
  val errorWithinBound = candidateError <= errorWide

  val forceAnchor = restartCountdownReg === 0.U
  val escape = forceAnchor || !quotientFits ||
    !candidateInDomain || !errorWithinBound
  val positiveCode = smallQuotient + 64.U
  val negativeCode = 64.U - smallQuotient
  val mappedCode = Mux(residualNegative, negativeCode, positiveCode)
  val candidateBits = candidate.asUInt()(sampleBits - 1, 0)
  val reconstructed = Mux(escape, io.in.bits.samples(0), candidateBits)

  io.out.valid := activeReg && io.in.valid && !inputMalformed
  io.out.bits.denseData := Mux(escape, 0.U, mappedCode)
  io.out.bits.needsSide := escape
  io.out.bits.sideData := Mux(escape, io.in.bits.samples(0), 0.U)
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd
  io.in.ready := activeReg && Mux(inputMalformed, true.B, io.out.ready)

  val configError = io.config.fire && configMalformed
  val streamError = io.in.fire && inputMalformed
  io.error.valid := configError || streamError
  io.error.bits := Mux(
    configError,
    StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation
  )

  when(streamError) {
    activeReg := false.B
  }

  when(io.out.fire) {
    previousReconstructedReg := reconstructed
    when(isLast) {
      activeReg := false.B
    }.otherwise {
      sampleIndexReg := sampleIndexReg + 1.U
      when(restartCountdownReg === 0.U) {
        restartCountdownReg := restartIntervalReg - 1.U
      }.otherwise {
        restartCountdownReg := restartCountdownReg - 1.U
      }
    }
  }
}

/** Emits the initial unsigned-UInt16 PEH1 mapper. */
object EmitPredictiveEscapeMapperUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeMapper(16, signedData = false, 4096),
    Array("--target-dir", "build/predictive_escape_mapper_u16")
  )
}
