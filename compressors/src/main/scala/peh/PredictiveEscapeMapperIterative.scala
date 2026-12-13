/*
 * ReMoZ | peh | PredictiveEscapeMapperIterative
 *
 * Timing-oriented implementation of the exact PEH1 mapper contract.
 * - RTL emitters: EmitPredictiveEscapeMapperIterativeUInt16,
 *   EmitPredictiveEscapeMapperIterativeQpc3UInt16.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._
import modularhwcomp.quantization.IterativeAsymmetricUnsignedDivider

/**
  * Timing-oriented implementation of the exact PEH1 mapper contract.
  *
  * The semantic mapper expresses `(abs(residual) + E) / (2E + 1)` as one
  * combinational divide. This version narrows the operands to the widths
  * implied by an 8-, 16-, or 32-bit sample and executes the same operation in
  * a compile-time grouped restoring divider. The selected default advances two
  * quotient bits per cycle. A non-anchor therefore takes several cycles,
  * but the compare/subtract timing path is short and independent of the frame
  * capacity. Anchors bypass the divider because their exact values are always
  * written to the side stream.
  *
  * Only one sample may be outstanding because each prediction depends on the
  * preceding reconstructed value. The output and reconstructed feedback are
  * registered and advance together on `out.fire`, preserving exact behavior
  * through arbitrary downstream stalls.
  */
class PredictiveEscapeMapperIterative(
    override val sampleBits: Int = 16,
    override val signedData: Boolean = false,
    override val maxFrameSamples: Int = 4096,
    val quotientBitsPerCycle: Int = 2
) extends PredictiveEscapeMapperBase(
      sampleBits,
      signedData,
      maxFrameSamples
    ) {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)

  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val RestartBits = math.max(1, log2Ceil(maxFrameSamples))
  private val DividendBits = sampleBits + 2
  private val DivisorBits = sampleBits + 1
  require(quotientBitsPerCycle >= 1 && quotientBitsPerCycle <= 4)
  require(DividendBits % quotientBitsPerCycle == 0,
    "quotientBitsPerCycle must divide the narrowed PEH1 dividend width")
  private val CandidateBits = sampleBits + 9
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1
  private val DomainMinimum =
    if (signedData) -(BigInt(1) << (sampleBits - 1)) else BigInt(0)
  private val DomainMaximum =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  private val divider = Module(new IterativeAsymmetricUnsignedDivider(
    DividendBits,
    DivisorBits,
    quotientBitsPerCycle
  ))

  val activeReg = RegInit(false.B)
  val sampleCountReg = RegInit(0.U(CountBits.W))
  val sampleIndexReg = RegInit(0.U(CountBits.W))
  val errorBoundReg = RegInit(0.U(32.W))
  val restartReloadReg = RegInit(0.U(RestartBits.W))
  val restartCountdownReg = RegInit(0.U(RestartBits.W))
  val previousReconstructedReg = RegInit(0.U(sampleBits.W))

  val transactionReg = RegInit(false.B)
  val divideLaunchPendingReg = RegInit(false.B)
  val numeratorReg = Reg(UInt(DividendBits.W))
  val divisorReg = Reg(UInt(DivisorBits.W))
  val stepReg = Reg(UInt(DivisorBits.W))
  val originalReg = Reg(UInt(sampleBits.W))
  val predictionReg = Reg(UInt(sampleBits.W))
  val residualNegativeReg = Reg(Bool())
  val transactionLastReg = Reg(Bool())
  val transactionFrameStartReg = Reg(Bool())
  val transactionFrameEndReg = Reg(Bool())
  val reconstructPendingReg = RegInit(false.B)
  val deltaMagnitudeReg = Reg(UInt((DivisorBits + 6).W))
  val quotientFitsReg = Reg(Bool())
  val smallQuotientReg = Reg(UInt(6.W))

  val outputReg = Reg(new DenseSideAtom(7, sampleBits))
  val outputValidReg = RegInit(false.B)
  val reconstructedReg = Reg(UInt(sampleBits.W))

  val configMalformed =
    io.config.bits.sampleCount === 0.U ||
      io.config.bits.sampleCount > maxFrameSamples.U ||
      io.config.bits.errorBound === 0.U ||
      io.config.bits.errorBound > MaxError.U(32.W) ||
      io.config.bits.restartInterval === 0.U ||
      io.config.bits.restartInterval > io.config.bits.sampleCount

  io.config.ready := !activeReg && !transactionReg
  io.busy := activeReg || transactionReg

  when(io.config.fire && !configMalformed) {
    activeReg := true.B
    sampleCountReg := io.config.bits.sampleCount
    sampleIndexReg := 0.U
    errorBoundReg := io.config.bits.errorBound
    // The countdown never stores the interval itself, only interval - 1.
    restartReloadReg := io.config.bits.restartInterval - 1.U
    restartCountdownReg := 0.U
    previousReconstructedReg := 0.U
  }

  val isFirst = sampleIndexReg === 0.U
  val isLast = sampleIndexReg === sampleCountReg - 1.U
  val inputMalformed = activeReg && !transactionReg && io.in.valid && (
    io.in.bits.nSamples =/= 1.U ||
      io.in.bits.frameStart =/= isFirst ||
      io.in.bits.frameEnd =/= isLast)

  val originalMath = Wire(SInt((sampleBits + 2).W))
  val predictionMath = Wire(SInt((sampleBits + 2).W))
  if (signedData) {
    originalMath := io.in.bits.samples(0).asSInt
    predictionMath := previousReconstructedReg.asSInt
  } else {
    originalMath := Cat(0.U(2.W), io.in.bits.samples(0)).asSInt
    predictionMath := Cat(0.U(2.W), previousReconstructedReg).asSInt
  }
  val residual = Wire(SInt((sampleBits + 3).W))
  residual := originalMath - predictionMath
  val residualNegative = residual < 0.S
  val residualMagnitude = Wire(UInt(DividendBits.W))
  residualMagnitude := Mux(
    residualNegative,
    (-residual).asUInt,
    residual.asUInt
  )
  val errorWide = Wire(UInt(DivisorBits.W))
  errorWide := errorBoundReg
  val inputStep = Wire(UInt(DivisorBits.W))
  inputStep := (errorWide << 1) + 1.U
  val inputNumerator = Wire(UInt(DividendBits.W))
  inputNumerator := residualMagnitude + errorWide

  io.in.ready := activeReg && !transactionReg

  divider.io.in.valid := divideLaunchPendingReg
  divider.io.in.bits.dividend := numeratorReg
  divider.io.in.bits.divisor := divisorReg
  when(divider.io.in.fire) {
    divideLaunchPendingReg := false.B
  }

  io.out.valid := outputValidReg
  io.out.bits := outputReg
  divider.io.out.ready := transactionReg && !reconstructPendingReg &&
    !outputValidReg

  // Reconstruct the candidate only after the exact quotient is registered by
  // the divider. Generous compile-time widths retain all 32-bit edge cases.
  val quotientMagnitude = divider.io.out.bits.quotient
  val quotientFits = quotientMagnitude <= 63.U
  val smallQuotient = quotientMagnitude(5, 0)
  val deltaMagnitude = smallQuotient * stepReg
  val predictionCandidate = Wire(SInt(CandidateBits.W))
  if (signedData) {
    predictionCandidate := predictionReg.asSInt
  } else {
    predictionCandidate := Cat(
      0.U((CandidateBits - sampleBits).W), predictionReg).asSInt
  }
  val deltaSigned = Cat(0.U(1.W), deltaMagnitudeReg).asSInt
  val candidate = Wire(SInt(CandidateBits.W))
  candidate := Mux(
    residualNegativeReg,
    predictionCandidate - deltaSigned,
    predictionCandidate + deltaSigned
  )
  val candidateInDomain =
    candidate >= DomainMinimum.S(CandidateBits.W) &&
      candidate <= DomainMaximum.S(CandidateBits.W)
  // With q = floor((|r| + E) / (2E + 1)), integer arithmetic guarantees
  // -E <= |r| - q(2E + 1) <= E. Recomputing that bound from the candidate
  // duplicated two carry chains and cannot change an exact mapper decision.
  val escape = !quotientFitsReg || !candidateInDomain
  val positiveCode = smallQuotientReg + 64.U
  val negativeCode = 64.U - smallQuotientReg
  val mappedCode = Mux(residualNegativeReg, negativeCode, positiveCode)
  val candidateBits = candidate.asUInt()(sampleBits - 1, 0)

  when(io.in.fire && !inputMalformed) {
    transactionReg := true.B
    originalReg := io.in.bits.samples(0)
    transactionLastReg := isLast
    transactionFrameStartReg := io.in.bits.frameStart
    transactionFrameEndReg := io.in.bits.frameEnd

    when(restartCountdownReg === 0.U) {
      // Anchors are exact by contract, so no arithmetic is necessary.
      outputReg.denseData := 0.U
      outputReg.needsSide := true.B
      outputReg.sideData := io.in.bits.samples(0)
      outputReg.frameStart := io.in.bits.frameStart
      outputReg.frameEnd := io.in.bits.frameEnd
      reconstructedReg := io.in.bits.samples(0)
      outputValidReg := true.B
    }.otherwise {
      numeratorReg := inputNumerator
      divisorReg := inputStep
      stepReg := inputStep
      predictionReg := previousReconstructedReg
      residualNegativeReg := residualNegative
      divideLaunchPendingReg := true.B
    }
  }

  when(divider.io.out.fire) {
    // Isolate the multiplier from candidate arithmetic and validity checks.
    deltaMagnitudeReg := deltaMagnitude
    quotientFitsReg := quotientFits
    smallQuotientReg := smallQuotient
    reconstructPendingReg := true.B
  }

  when(reconstructPendingReg) {
    outputReg.denseData := Mux(escape, 0.U, mappedCode)
    outputReg.needsSide := escape
    outputReg.sideData := Mux(escape, originalReg, 0.U)
    outputReg.frameStart := transactionFrameStartReg
    outputReg.frameEnd := transactionFrameEndReg
    reconstructedReg := Mux(escape, originalReg, candidateBits)
    outputValidReg := true.B
    reconstructPendingReg := false.B
  }

  when(io.out.fire) {
    outputValidReg := false.B
    transactionReg := false.B
    previousReconstructedReg := reconstructedReg
    when(transactionLastReg) {
      activeReg := false.B
    }.otherwise {
      sampleIndexReg := sampleIndexReg + 1.U
      when(restartCountdownReg === 0.U) {
        restartCountdownReg := restartReloadReg
      }.otherwise {
        restartCountdownReg := restartCountdownReg - 1.U
      }
    }
  }

  val configError = io.config.fire && configMalformed
  val streamError = io.in.fire && inputMalformed
  val dividerError = divider.io.error.valid
  io.error.valid := configError || streamError || dividerError
  io.error.bits := Mux(
    configError,
    StreamStatus.UnsupportedConfig,
    Mux(
      streamError,
      StreamStatus.ProtocolViolation,
      StreamStatus.InternalError
    )
  )

  when(streamError || dividerError) {
    activeReg := false.B
    transactionReg := false.B
    divideLaunchPendingReg := false.B
    reconstructPendingReg := false.B
    outputValidReg := false.B
  }
}

/** Emits the standalone UInt16 timing candidate used for OOC qualification. */
object EmitPredictiveEscapeMapperIterativeUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeMapperIterative(16, signedData = false, 4096),
    Array("--target-dir", "build/predictive_escape_mapper_iterative_u16")
  )
}

/** Emits the bounded UInt16 three-bit/cycle mapper timing experiment. */
object EmitPredictiveEscapeMapperIterativeQpc3UInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeMapperIterative(
      16, signedData = false, 4096, quotientBitsPerCycle = 3),
    Array(
      "--target-dir",
      "build/predictive_escape_mapper_iterative_qpc3_u16"
    )
  )
}
