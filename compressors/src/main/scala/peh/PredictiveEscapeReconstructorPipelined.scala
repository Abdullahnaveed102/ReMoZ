/*
 * ReMoZ | peh | PredictiveEscapeReconstructorPipelined
 *
 * Registered-arithmetic inverse of the PEH1 dense/side semantic stream.
 * - RTL emitter: EmitPredictiveEscapeReconstructorPipelinedUInt16.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Registered-arithmetic inverse of the PEH1 dense/side semantic stream.
  *
  * The reference reconstructor evaluates the runtime residual multiply,
  * prediction add/subtract, domain checks, and error fan-out in one cycle. This
  * implementation preserves the same ordered feedback recurrence but separates
  * non-escape processing into input capture, multiply, resolve, and output
  * stages. Only one sample is active because the next prediction depends on the
  * previously committed reconstruction; arbitrary output stalls therefore
  * cannot change arithmetic state or accept a dependent sample early.
  *
  * Escape anchors bypass the multiplier but still pass through the registered
  * output boundary. Structural and arithmetic failures publish no sample and
  * return to the configuration boundary for local recovery.
  */
class PredictiveEscapeReconstructorPipelined(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)

  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val StepBits = 33
  private val CodeMagnitudeBits = 7
  private val DeltaBits = StepBits + CodeMagnitudeBits
  private val CandidateBits = math.max(sampleBits + 2, DeltaBits + 2)
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new PredictiveEscapeReconstructorIO(
    maxFrameSamples,
    sampleBits
  ))

  val sAccept :: sMultiply :: sResolve :: sOutput :: Nil = Enum(4)
  val stateReg = RegInit(sAccept)
  val activeReg = RegInit(false.B)
  val sampleCountReg = RegInit(0.U(CountBits.W))
  val sampleIndexReg = RegInit(0.U(CountBits.W))
  val errorBoundReg = RegInit(0.U(32.W))
  val restartIntervalReg = RegInit(0.U(CountBits.W))
  val restartCountdownReg = RegInit(0.U(CountBits.W))
  val previousReconstructedReg = RegInit(0.U(sampleBits.W))

  val atomReg = Reg(new DenseSideAtom(7, sampleBits))
  val codeNegativeReg = RegInit(false.B)
  val codeMagnitudeReg = RegInit(0.U(CodeMagnitudeBits.W))
  val deltaMagnitudeReg = RegInit(0.U(DeltaBits.W))
  val reconstructedReg = RegInit(0.U(sampleBits.W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  val configMalformed =
    io.config.bits.sampleCount === 0.U ||
      io.config.bits.sampleCount > maxFrameSamples.U ||
      io.config.bits.errorBound === 0.U ||
      io.config.bits.errorBound > MaxError.U(32.W) ||
      io.config.bits.restartInterval === 0.U ||
      io.config.bits.restartInterval > io.config.bits.sampleCount
  val configError = io.config.fire && configMalformed

  io.config.ready := !activeReg && stateReg === sAccept && !errorValidReg
  io.busy := activeReg

  val isFirst = sampleIndexReg === 0.U
  val isLast = sampleIndexReg === sampleCountReg - 1.U
  val inputEscape = io.in.bits.denseData === 0.U
  val forceAnchor = restartCountdownReg === 0.U
  val markerMalformed =
    io.in.bits.frameStart =/= isFirst ||
      io.in.bits.frameEnd =/= isLast
  val sideMalformed =
    io.in.bits.needsSide =/= inputEscape ||
      (!inputEscape && io.in.bits.sideData =/= 0.U)
  val restartMalformed = forceAnchor && !inputEscape
  val structuralMalformed =
    markerMalformed || sideMalformed || restartMalformed

  val centeredCode = Cat(0.U(1.W), io.in.bits.denseData).asSInt - 64.S
  val inputCodeNegative = centeredCode < 0.S
  val inputCodeMagnitude = Mux(
    inputCodeNegative,
    (-centeredCode).asUInt,
    centeredCode.asUInt
  )(CodeMagnitudeBits - 1, 0)

  io.in.ready := activeReg && stateReg === sAccept

  val stepWide = Wire(UInt(StepBits.W))
  stepWide := Cat(errorBoundReg, 0.U(1.W)) + 1.U
  val multipliedDelta = codeMagnitudeReg * stepWide

  val predictionWide = Wire(SInt(CandidateBits.W))
  if (signedData) {
    predictionWide := previousReconstructedReg.asSInt.pad(CandidateBits)
  } else {
    predictionWide := Cat(
      0.U((CandidateBits - sampleBits).W),
      previousReconstructedReg
    ).asSInt
  }
  val deltaWide = Cat(
    0.U((CandidateBits - DeltaBits).W),
    deltaMagnitudeReg
  ).asSInt
  val resolvedCandidate = Mux(
    codeNegativeReg,
    predictionWide - deltaWide,
    predictionWide + deltaWide
  )
  private val DomainMinimum =
    if (signedData) -(BigInt(1) << (sampleBits - 1)) else BigInt(0)
  private val DomainMaximum =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1
  val resolvedCandidateInDomain =
    resolvedCandidate >= DomainMinimum.S(CandidateBits.W) &&
      resolvedCandidate <= DomainMaximum.S(CandidateBits.W)

  io.out.valid := activeReg && stateReg === sOutput
  io.out.bits.samples(0) := reconstructedReg
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := atomReg.frameStart
  io.out.bits.frameEnd := atomReg.frameEnd

  io.error.valid := configError || errorValidReg
  io.error.bits := Mux(
    configError,
    StreamStatus.UnsupportedConfig,
    errorStatusReg
  )
  errorValidReg := false.B

  when(io.config.fire) {
    when(configMalformed) {
      activeReg := false.B
      stateReg := sAccept
    }.otherwise {
      activeReg := true.B
      stateReg := sAccept
      sampleCountReg := io.config.bits.sampleCount
      sampleIndexReg := 0.U
      errorBoundReg := io.config.bits.errorBound
      restartIntervalReg := io.config.bits.restartInterval
      restartCountdownReg := 0.U
      previousReconstructedReg := 0.U
    }
  }

  when(io.in.fire) {
    when(structuralMalformed) {
      activeReg := false.B
      stateReg := sAccept
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      atomReg := io.in.bits
      when(inputEscape) {
        reconstructedReg := io.in.bits.sideData
        stateReg := sOutput
      }.otherwise {
        codeNegativeReg := inputCodeNegative
        codeMagnitudeReg := inputCodeMagnitude
        stateReg := sMultiply
      }
    }
  }

  when(activeReg && stateReg === sMultiply) {
    deltaMagnitudeReg := multipliedDelta
    stateReg := sResolve
  }

  when(activeReg && stateReg === sResolve) {
    when(resolvedCandidateInDomain) {
      reconstructedReg := resolvedCandidate.asUInt()(sampleBits - 1, 0)
      stateReg := sOutput
    }.otherwise {
      activeReg := false.B
      stateReg := sAccept
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ArithmeticOverflow
    }
  }

  when(io.out.fire) {
    previousReconstructedReg := reconstructedReg
    stateReg := sAccept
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

/** Emits the 64-sample UInt16 registered-arithmetic PEH1 inverse core. */
object EmitPredictiveEscapeReconstructorPipelinedUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeReconstructorPipelined(
      16,
      signedData = false,
      maxFrameSamples = 64
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_reconstructor_pipelined_u16"
    )
  )
}
