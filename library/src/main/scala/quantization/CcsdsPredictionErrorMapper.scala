/*
 * ReMoZ | quantization | CcsdsPredictionErrorMapper, CcsdsPredictionErrorUnmapper
 *
 * - Input: in (CodeBeat).
 * - Output: out (CodeBeat).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.CodeBeat

/** Numeric helpers shared by the CCSDS 121 boundary mapper and its inverse. */
private[quantization] object CcsdsPredictionErrorMapping {
  def requireParameters(sampleBits: Int): Unit =
    require(
      sampleBits >= 2 && sampleBits <= 32,
      "CCSDS prediction-error mapping supports integer widths 2 through 32"
    )

  /** Monotone rank: UInt is unchanged; SInt is biased by flipping its sign bit. */
  def sampleToRank(sample: UInt, sampleBits: Int, signedData: Boolean): UInt =
    if (signedData) Cat(~sample(sampleBits - 1), sample(sampleBits - 2, 0))
    else sample

  /** Reciprocal conversion from the monotone rank to stored sample bits. */
  def rankToSample(rank: UInt, sampleBits: Int, signedData: Boolean): UInt =
    if (signedData) Cat(~rank(sampleBits - 1), rank(sampleBits - 2, 0))
    else rank

  def extendReference(sample: UInt, sampleBits: Int, signedData: Boolean): UInt =
    if (signedData) Cat(sample(sampleBits - 1), sample)
    else Cat(0.U(1.W), sample)
}

/**
  * Applies the CCSDS 121 boundary-aware prediction-error mapping.
  *
  * The input is a Unit-Delay stream: its first code is the absolute reference
  * and subsequent `sampleBits + 1` codes are signed prediction errors.  The
  * first output code preserves the reference bits; subsequent equal-width
  * unsigned codes use the CCSDS theta rule, which avoids ranks outside the
  * finite source domain near its lower and upper boundaries.  The mapper
  * reconstructs the current sample internally only to update its predictor;
  * it does not replace the separately reusable Unit-Delay reconstructor.
  */
class CcsdsPredictionErrorMapper(
    val sampleBits: Int = 16,
    val signedData: Boolean = false
) extends Module {
  CcsdsPredictionErrorMapping.requireParameters(sampleBits)
  val errorBits: Int = sampleBits + 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new CodeBeat(1, errorBits)))
    val out = Decoupled(new CodeBeat(1, sampleBits))
  })

  val previousSampleReg = RegInit(0.U(sampleBits.W))
  val frameOpenReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val outBitsReg = Reg(new CodeBeat(1, sampleBits))

  val previousRank = CcsdsPredictionErrorMapping.sampleToRank(
    previousSampleReg, sampleBits, signedData)
  val upperDistance = ((BigInt(1) << sampleBits) - 1).U(sampleBits.W) - previousRank
  val theta = Mux(previousRank <= upperDistance, previousRank, upperDistance)

  val error = io.in.bits.codes(0).asSInt
  val errorWide = Cat(error(errorBits - 1), error.asUInt).asSInt
  val previousRankWide = Cat(0.U(2.W), previousRank).asSInt
  val currentRankWide = previousRankWide + errorWide
  val currentRank = currentRankWide.asUInt()(sampleBits - 1, 0)
  val currentSample = CcsdsPredictionErrorMapping.rankToSample(
    currentRank, sampleBits, signedData)

  val negative = errorWide < 0.S
  val magnitudeWide = Mux(negative, (-errorWide).asUInt, errorWide.asUInt)
  val magnitude = magnitudeWide(sampleBits - 1, 0)
  val withinNearestBoundary = magnitude <= theta
  val doubledMagnitude = Cat(magnitude, 0.U(1.W))
  val mappedCentral = Mux(
    negative,
    doubledMagnitude - 1.U,
    doubledMagnitude
  )
  val mappedBoundary = Cat(0.U(1.W), theta) + Cat(0.U(1.W), magnitude)
  val mappedWide = Mux(withinNearestBoundary, mappedCentral, mappedBoundary)

  val reference = io.in.bits.codes(0)(sampleBits - 1, 0)
  val canonicalReference = CcsdsPredictionErrorMapping.extendReference(
    reference, sampleBits, signedData)

  io.in.ready := !outValidReg || io.out.ready
  io.out.valid := outValidReg
  io.out.bits := outBitsReg

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "CcsdsPredictionErrorMapper accepts exactly one code per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "CcsdsPredictionErrorMapper frameStart must mark exactly the block reference")
    when(io.in.bits.frameStart) {
      assert(io.in.bits.codes(0) === canonicalReference,
        "CcsdsPredictionErrorMapper reference code is not canonically extended")
    }.otherwise {
      assert(!currentRankWide(errorBits),
        "CcsdsPredictionErrorMapper prediction error reconstructs below the source range")
      assert(currentRankWide.asUInt <=
        ((BigInt(1) << sampleBits) - 1).U((sampleBits + 2).W),
        "CcsdsPredictionErrorMapper prediction error reconstructs above the source range")
      assert(mappedWide(errorBits - 1) === false.B,
        "CcsdsPredictionErrorMapper escaped its sample-width codomain")
    }

    when(io.in.bits.frameStart) {
      previousSampleReg := reference
      outBitsReg.codes(0) := reference
    }.otherwise {
      previousSampleReg := currentSample
      outBitsReg.codes(0) := mappedWide(sampleBits - 1, 0)
    }
    frameOpenReg := !io.in.bits.frameEnd
    outBitsReg.nCodes := 1.U
    outBitsReg.frameStart := io.in.bits.frameStart
    outBitsReg.frameEnd := io.in.bits.frameEnd
    outValidReg := true.B
  }.elsewhen(io.out.fire) {
    outValidReg := false.B
  }
}

/**
  * Inverts the CCSDS 121 boundary-aware mapping into a Unit-Delay error stream.
  *
  * The first input code is the uncoded reference.  Every later n-bit mapped
  * value is a bijection for the current predictor and therefore yields one
  * exact signed `(n + 1)`-bit error.  The inverse reconstructs a private copy
  * of the current sample to advance the predictor, while its public output
  * remains the generic Unit-Delay code domain expected by the reconstructor.
  */
class CcsdsPredictionErrorUnmapper(
    val sampleBits: Int = 16,
    val signedData: Boolean = false
) extends Module {
  CcsdsPredictionErrorMapping.requireParameters(sampleBits)
  val errorBits: Int = sampleBits + 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new CodeBeat(1, sampleBits)))
    val out = Decoupled(new CodeBeat(1, errorBits))
  })

  val previousSampleReg = RegInit(0.U(sampleBits.W))
  val frameOpenReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val outBitsReg = Reg(new CodeBeat(1, errorBits))

  val previousRank = CcsdsPredictionErrorMapping.sampleToRank(
    previousSampleReg, sampleBits, signedData)
  val upperDistance = ((BigInt(1) << sampleBits) - 1).U(sampleBits.W) - previousRank
  val theta = Mux(previousRank <= upperDistance, previousRank, upperDistance)
  val twiceTheta = Cat(theta, 0.U(1.W))
  val mapped = io.in.bits.codes(0)
  val mappedWide = Cat(0.U(1.W), mapped)
  val central = mappedWide <= twiceTheta
  val odd = mapped(0)

  val half = mapped >> 1
  val centralMagnitude = Mux(odd, half + 1.U, half)
  val centralPositive = Cat(0.U(1.W), centralMagnitude).asSInt
  val boundaryMagnitude = mappedWide - Cat(0.U(1.W), theta)
  val boundaryPositive = boundaryMagnitude.asSInt
  val lowerBoundaryNearest = previousRank <= upperDistance
  val predictionError = Wire(SInt(errorBits.W))
  when(central) {
    predictionError := Mux(odd, -centralPositive, centralPositive)
  }.otherwise {
    predictionError := Mux(
      lowerBoundaryNearest,
      boundaryPositive,
      -boundaryPositive
    )
  }

  val previousRankWide = Cat(0.U(2.W), previousRank).asSInt
  val errorWide = Cat(predictionError(errorBits - 1), predictionError.asUInt).asSInt
  val currentRankWide = previousRankWide + errorWide
  val currentRank = currentRankWide.asUInt()(sampleBits - 1, 0)
  val currentSample = CcsdsPredictionErrorMapping.rankToSample(
    currentRank, sampleBits, signedData)
  val reference = io.in.bits.codes(0)

  io.in.ready := !outValidReg || io.out.ready
  io.out.valid := outValidReg
  io.out.bits := outBitsReg

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "CcsdsPredictionErrorUnmapper accepts exactly one code per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "CcsdsPredictionErrorUnmapper frameStart must mark exactly the block reference")
    when(!io.in.bits.frameStart) {
      assert(!currentRankWide(errorBits),
        "CcsdsPredictionErrorUnmapper reconstructed below the source range")
      assert(currentRankWide.asUInt <=
        ((BigInt(1) << sampleBits) - 1).U((sampleBits + 2).W),
        "CcsdsPredictionErrorUnmapper reconstructed above the source range")
    }

    when(io.in.bits.frameStart) {
      previousSampleReg := reference
      outBitsReg.codes(0) := CcsdsPredictionErrorMapping.extendReference(
        reference, sampleBits, signedData)
    }.otherwise {
      previousSampleReg := currentSample
      outBitsReg.codes(0) := predictionError.asUInt
    }
    frameOpenReg := !io.in.bits.frameEnd
    outBitsReg.nCodes := 1.U
    outBitsReg.frameStart := io.in.bits.frameStart
    outBitsReg.frameEnd := io.in.bits.frameEnd
    outValidReg := true.B
  }.elsewhen(io.out.fire) {
    outValidReg := false.B
  }
}

object EmitCcsdsPredictionErrorMapperUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new CcsdsPredictionErrorMapper(16, signedData = false),
    Array("--target-dir", "build/ccsds_prediction_error_mapper_uint16")
  )
}

object EmitCcsdsPredictionErrorUnmapperUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new CcsdsPredictionErrorUnmapper(16, signedData = false),
    Array("--target-dir", "build/ccsds_prediction_error_unmapper_uint16")
  )
}
