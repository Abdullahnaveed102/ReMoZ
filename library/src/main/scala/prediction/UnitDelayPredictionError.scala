/*
 * ReMoZ | prediction | UnitDelayPredictionErrorDecoder, UnitDelayPredictionErrorEncoder
 *
 * Shared elaboration helpers for the reciprocal Unit-Delay pair.
 * - Methods: requireParameters, extendSample, resultFits.
 */

package modularhwcomp.prediction

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{CodeBeat, SampleBeat}

/** Shared elaboration helpers for the reciprocal Unit-Delay pair. */
private[prediction] object UnitDelayPredictionError {
  def requireParameters(sampleBits: Int): Unit =
    require(
      sampleBits >= 2 && sampleBits <= 32,
      "Unit-Delay integer samples must be from 2 through 32 bits"
    )

  /** Extend one stored sample into the signed `sampleBits + 1` numeric domain. */
  def extendSample(sample: UInt, sampleBits: Int, signedData: Boolean): SInt =
    if (signedData) Cat(sample(sampleBits - 1), sample).asSInt
    else Cat(0.U(1.W), sample).asSInt

  /** True when a signed wide result belongs to the configured source domain. */
  def resultFits(value: SInt, sampleBits: Int, signedData: Boolean): Bool = {
    val width = sampleBits + 2
    if (signedData) {
      val minimum = (-(BigInt(1) << (sampleBits - 1))).S(width.W)
      val maximum = ((BigInt(1) << (sampleBits - 1)) - 1).S(width.W)
      value >= minimum && value <= maximum
    } else {
      val maximum = ((BigInt(1) << sampleBits) - 1).S(width.W)
      value >= 0.S(width.W) && value <= maximum
    }
  }
}

/**
  * Produces the exact Unit-Delay prediction-error stream for framed integers.
  *
  * Each accepted beat carries exactly one sample.  The first code of a frame
  * is the sign- or zero-extended absolute reference sample; every later code
  * is `current - previous`.  The extra output bit covers the complete signed
  * difference range for both UInt and two's-complement SInt source domains.
  * A registered one-entry output keeps the previous-sample state aligned with
  * ready/valid backpressure and holds every stalled result stable.
  */
class UnitDelayPredictionErrorEncoder(
    val sampleBits: Int = 16,
    val signedData: Boolean = false
) extends Module {
  UnitDelayPredictionError.requireParameters(sampleBits)
  val codeBits: Int = sampleBits + 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new CodeBeat(1, codeBits))
  })

  val previousReg = RegInit(0.U(sampleBits.W))
  val frameOpenReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val outBitsReg = Reg(new CodeBeat(1, codeBits))

  val current = UnitDelayPredictionError.extendSample(
    io.in.bits.samples(0), sampleBits, signedData)
  val previous = UnitDelayPredictionError.extendSample(
    previousReg, sampleBits, signedData)
  val predictionError = Mux(io.in.bits.frameStart, current, current - previous)

  io.in.ready := !outValidReg || io.out.ready
  io.out.valid := outValidReg
  io.out.bits := outBitsReg

  when(io.in.fire) {
    assert(io.in.bits.nSamples === 1.U,
      "UnitDelayPredictionErrorEncoder accepts exactly one sample per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "UnitDelayPredictionErrorEncoder frameStart must mark exactly the first sample")

    previousReg := io.in.bits.samples(0)
    frameOpenReg := !io.in.bits.frameEnd
    outBitsReg.codes(0) := predictionError.asUInt
    outBitsReg.nCodes := 1.U
    outBitsReg.frameStart := io.in.bits.frameStart
    outBitsReg.frameEnd := io.in.bits.frameEnd
    outValidReg := true.B
  }.elsewhen(io.out.fire) {
    outValidReg := false.B
  }
}

/**
  * Reconstructs framed integers from the reciprocal Unit-Delay error stream.
  *
  * The first code is an absolute sign- or zero-extended reference.  Later
  * codes are added to the previous reconstructed sample.  Range and framing
  * assertions describe producer-domain preconditions: a conforming upstream
  * Unit-Delay encoder, or the reciprocal CCSDS boundary unmapper, satisfies
  * them by construction.  State advances only on an accepted transfer.
  */
class UnitDelayPredictionErrorDecoder(
    val sampleBits: Int = 16,
    val signedData: Boolean = false
) extends Module {
  UnitDelayPredictionError.requireParameters(sampleBits)
  val codeBits: Int = sampleBits + 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new CodeBeat(1, codeBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
  })

  val previousReg = RegInit(0.U(sampleBits.W))
  val frameOpenReg = RegInit(false.B)

  val previous = UnitDelayPredictionError.extendSample(
    previousReg, sampleBits, signedData)
  val previousWide = Cat(previous(codeBits - 1), previous.asUInt).asSInt
  val code = io.in.bits.codes(0).asSInt
  val codeWide = Cat(code(codeBits - 1), code.asUInt).asSInt
  val reconstructedWide = Mux(
    io.in.bits.frameStart,
    codeWide,
    previousWide + codeWide
  )
  val reconstructed = reconstructedWide.asUInt()(sampleBits - 1, 0)

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.samples(0) := reconstructed
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "UnitDelayPredictionErrorDecoder accepts exactly one code per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "UnitDelayPredictionErrorDecoder frameStart must mark exactly the first code")
    assert(
      UnitDelayPredictionError.resultFits(
        reconstructedWide, sampleBits, signedData),
      "UnitDelayPredictionErrorDecoder reconstruction is outside the source integer domain"
    )

    previousReg := reconstructed
    frameOpenReg := !io.in.bits.frameEnd
  }
}

object EmitUnitDelayPredictionErrorEncoderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new UnitDelayPredictionErrorEncoder(16, signedData = false),
    Array("--target-dir", "build/unit_delay_prediction_error_encoder_uint16")
  )
}

object EmitUnitDelayPredictionErrorDecoderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new UnitDelayPredictionErrorDecoder(16, signedData = false),
    Array("--target-dir", "build/unit_delay_prediction_error_decoder_uint16")
  )
}
