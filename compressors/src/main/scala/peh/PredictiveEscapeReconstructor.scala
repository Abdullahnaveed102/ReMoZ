/*
 * ReMoZ | peh | PredictiveEscapeReconstructor
 *
 * Inverse of PredictiveEscapeMapper at the dense/side semantic boundary.
 * - Definitions: PredictiveEscapeReconstructorIO,
 *   EmitPredictiveEscapeReconstructorUInt16.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Shared interface for semantic-reference and registered PEH1 reconstructors. */
class PredictiveEscapeReconstructorIO(
    val maxFrameSamples: Int,
    val sampleBits: Int
) extends Bundle {
  val config = Flipped(Decoupled(
    new PredictiveEscapeConfig(maxFrameSamples, sampleBits)))
  val in = Flipped(Decoupled(new DenseSideAtom(7, sampleBits)))
  val out = Decoupled(new SampleBeat(1, sampleBits))
  val error = Valid(StreamStatus())
  val busy = Output(Bool())
}

/**
  * Inverse of [[PredictiveEscapeMapper]] at the dense/side semantic boundary.
  *
  * Code zero consumes an exact side value and resets reconstructed feedback.
  * Codes 1..127 recover signed residual indices -63..63 around code 64. Every
  * configured restart must be an escape anchor. Domain or structural failures
  * terminate the current frame before the invalid sample is released.
  */
class PredictiveEscapeReconstructor(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)

  private val countBits = log2Ceil(maxFrameSamples + 1)
  private val mathBits = 70
  private val maxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new PredictiveEscapeReconstructorIO(
    maxFrameSamples,
    sampleBits
  ))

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
  val isEscape = io.in.bits.denseData === 0.U
  val forceAnchor = restartCountdownReg === 0.U

  val predictionMath = Wire(SInt(mathBits.W))
  if (signedData) {
    predictionMath := previousReconstructedReg.asSInt
  } else {
    predictionMath := Cat(0.U((mathBits - sampleBits).W),
      previousReconstructedReg).asSInt
  }
  val errorWide = Wire(UInt((mathBits + 1).W))
  errorWide := errorBoundReg
  val stepWide = Wire(UInt((mathBits + 1).W))
  stepWide := (errorWide << 1) + 1.U

  val codeCentered = Wire(SInt(9.W))
  codeCentered := Cat(0.U(1.W), io.in.bits.denseData).asSInt - 64.S
  val codeNegative = codeCentered < 0.S
  val codeMagnitude = Wire(UInt(7.W))
  codeMagnitude := Mux(
    codeNegative,
    (-codeCentered).asUInt,
    codeCentered.asUInt
  )
  val deltaMagnitude = Wire(UInt((mathBits + 2).W))
  deltaMagnitude := codeMagnitude * stepWide
  val deltaSigned = Cat(0.U(1.W), deltaMagnitude).asSInt
  val candidate = Wire(SInt((mathBits + 3).W))
  candidate := Mux(
    codeNegative,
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

  val markerMalformed =
    io.in.bits.frameStart =/= isFirst ||
    io.in.bits.frameEnd =/= isLast
  val sideMalformed =
    io.in.bits.needsSide =/= isEscape ||
    (!isEscape && io.in.bits.sideData =/= 0.U)
  val restartMalformed = forceAnchor && !isEscape
  val arithmeticMalformed = !isEscape && !candidateInDomain
  val inputMalformed = activeReg && io.in.valid && (
    markerMalformed || sideMalformed || restartMalformed || arithmeticMalformed)

  val candidateBits = candidate.asUInt()(sampleBits - 1, 0)
  val reconstructed = Mux(isEscape, io.in.bits.sideData, candidateBits)

  io.out.valid := activeReg && io.in.valid && !inputMalformed
  io.out.bits.samples(0) := reconstructed
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd
  io.in.ready := activeReg && Mux(inputMalformed, true.B, io.out.ready)

  val configError = io.config.fire && configMalformed
  val streamError = io.in.fire && inputMalformed
  io.error.valid := configError || streamError
  io.error.bits := Mux(
    configError,
    StreamStatus.UnsupportedConfig,
    Mux(arithmeticMalformed,
      StreamStatus.ArithmeticOverflow,
      StreamStatus.MalformedStream)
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

/** Emits the initial unsigned-UInt16 PEH1 inverse semantic core. */
object EmitPredictiveEscapeReconstructorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeReconstructor(16, signedData = false, 4096),
    Array("--target-dir", "build/predictive_escape_reconstructor_u16")
  )
}
