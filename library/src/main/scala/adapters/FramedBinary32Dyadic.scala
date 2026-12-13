/*
 * ReMoZ | adapters | FramedBinary32Dyadic
 *
 * Exact software and RTL formulas for the canonical binary32 dyadic image.
 * - Methods: decodeFiniteNormal, encodeFiniteNormal, requireLanes.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.{
  Binary32CanonicalDyadicBeat,
  Binary32DyadicConstants,
  FloatingDomainSplitBeat
}

/** Exact software and RTL formulas for the canonical binary32 dyadic image. */
object Binary32CanonicalDyadic {
  val MaximumCoefficientMagnitude: BigInt = (BigInt(1) << 24) - 1
  val MinimumBinaryExponent = -149
  val MaximumBinaryExponent = 127

  /** One unique nonzero exact value `coefficient * 2^binaryExponent`. */
  final case class Value(coefficient: BigInt, binaryExponent: Int) {
    require(coefficient != null, "dyadic coefficient cannot be null")
    require(coefficient != 0, "finite-normal dyadic coefficient cannot be zero")
    require(
      coefficient.abs <= MaximumCoefficientMagnitude,
      "finite-normal dyadic coefficient magnitude exceeds 24 bits"
    )
    require(
      coefficient.abs.testBit(0),
      "canonical nonzero dyadic coefficient must be odd"
    )
    require(
      binaryExponent >= MinimumBinaryExponent &&
        binaryExponent <= MaximumBinaryExponent,
      "canonical binary32 dyadic exponent is outside [-149, 127]"
    )
    private val highestBit = coefficient.abs.bitLength - 1
    private val biasedExponent = BigInt(binaryExponent) + highestBit + 127
    require(
      biasedExponent >= 1 && biasedExponent <= 254,
      "canonical dyadic value is not an IEEE binary32 finite normal"
    )
  }

  private def checkedWord(storedBits: BigInt): BigInt = {
    require(storedBits != null, "binary32 stored bits cannot be null")
    require(
      storedBits >= 0 && storedBits < (BigInt(1) << 32),
      "binary32 stored bits must fit exactly in 32 unsigned bits"
    )
    storedBits
  }

  private def trailingZeros(value: BigInt): Int = {
    require(value > 0, "trailing-zero input must be positive")
    value.lowestSetBit
  }

  /** Decode exactly one finite-normal binary32 word to its unique odd form. */
  def decodeFiniteNormal(storedBits: BigInt): Value = {
    val word = checkedWord(storedBits)
    val classification = FloatingStoredPatternClassifier.classifyStoredBits(
      word,
      ScalarFormat.binary32
    )
    require(
      classification.isNormal,
      "canonical dyadic decoding accepts only binary32 finite normals"
    )
    val negative = word.testBit(31)
    val biasedExponent = ((word >> 23) & 0xff).toInt
    val significand = (BigInt(1) << 23) | (word & 0x7fffff)
    val normalizationShift = trailingZeros(significand)
    val magnitude = significand >> normalizationShift
    val coefficient = if (negative) -magnitude else magnitude
    Value(
      coefficient,
      biasedExponent - 150 + normalizationShift
    )
  }

  /**
    * Encode exactly one canonical dyadic in the finite-normal binary32 image.
    * No rounding, subnormal generation, saturation, or infinity conversion is
    * performed; values outside the reciprocal image are rejected.
    */
  def encodeFiniteNormal(value: Value): BigInt = {
    require(value != null, "canonical dyadic value cannot be null")
    val magnitude = value.coefficient.abs
    val highestBit = magnitude.bitLength - 1
    val biasedExponent = value.binaryExponent + highestBit + 127
    val normalizationShift = 23 - highestBit
    val significand = magnitude << normalizationShift
    val sign = if (value.coefficient < 0) BigInt(1) << 31 else BigInt(0)
    sign |
      (BigInt(biasedExponent) << 23) |
      (significand & 0x7fffff)
  }

  /** Convenience checked inverse without constructing a value at the callsite. */
  def encodeFiniteNormal(coefficient: BigInt, binaryExponent: Int): BigInt =
    encodeFiniteNormal(Value(coefficient, binaryExponent))

  private[adapters] def encodeLane(storedBits: UInt): (SInt, SInt) = {
    val significand = Cat(1.U(1.W), storedBits(22, 0))
    val normalizationShift = PriorityEncoder(significand)
    val magnitude = (significand >> normalizationShift)(23, 0)
    val positiveCoefficient = Cat(0.U(1.W), magnitude).asSInt
    val coefficient = Mux(
      storedBits(31),
      -positiveCoefficient,
      positiveCoefficient
    )

    val biasedExponent = Cat(0.U(2.W), storedBits(30, 23)).asSInt
    val shiftWide = normalizationShift.pad(10).asSInt
    val exponentWide = biasedExponent - 150.S(10.W) + shiftWide
    (coefficient, exponentWide(8, 0).asSInt)
  }

  private[adapters] final case class DecodedLane(
      storedBits: UInt,
      magnitude: UInt,
      biasedExponent: SInt,
      canonical: Bool
  )

  private[adapters] def decodeLane(
      coefficient: SInt,
      binaryExponent: SInt
  ): DecodedLane = {
    val coefficientBits = coefficient.asUInt
    val negated = (~coefficientBits).asUInt + 1.U
    val magnitude = Mux(coefficient < 0.S, negated, coefficientBits)
    val magnitude24 = magnitude(23, 0)
    val leadingZeros = PriorityEncoder(Reverse(magnitude24))
    val highestBit = 23.U(5.W) - leadingZeros
    val exponentWide =
      binaryExponent.pad(11) + highestBit.pad(11).asSInt + 127.S(11.W)
    val normalizationShift = 23.U(5.W) - highestBit
    val significand = (magnitude24 << normalizationShift)(23, 0)
    val storedBits = Cat(
      coefficient < 0.S,
      exponentWide.asUInt(7, 0),
      significand(22, 0)
    )

    val coefficientInRange = !magnitude(24) && magnitude24.orR
    val exponentInCanonicalRange =
      binaryExponent >= MinimumBinaryExponent.S(9.W) &&
        binaryExponent <= MaximumBinaryExponent.S(9.W)
    val finiteNormalImage = exponentWide >= 1.S && exponentWide <= 254.S
    DecodedLane(
      storedBits,
      magnitude,
      exponentWide,
      coefficientInRange && magnitude24(0) &&
        exponentInCanonicalRange && finiteNormalImage
    )
  }
}

/** Canonical record assertions shared by the reciprocal RTL pair. */
private[adapters] object FramedBinary32Dyadic {
  private val binary32Parameters =
    FloatingStoredPatternClassifier.requireParameters(ScalarFormat.binary32)

  def requireLanes(lanes: Int): Unit =
    require(lanes >= 1, "framed binary32 dyadic lanes must be positive")

  def assertCanonicalDyadic(
      beat: Binary32CanonicalDyadicBeat,
      lanes: Int
  ): Unit = {
    when(beat.nSamples < 1.U || beat.nSamples > lanes.U) {
      assert(false.B, "binary32 dyadic nSamples must be in [1, lanes]")
    }
    for (lane <- 0 until lanes) {
      val active = lane.U < beat.nSamples
      val bypass = beat.bypassMask(lane)
      val decoded = Binary32CanonicalDyadic.decodeLane(
        beat.coefficient(lane), beat.binaryExponent(lane))
      when(active) {
        when(bypass) {
          assert(
            beat.coefficient(lane) === 0.S &&
              beat.binaryExponent(lane) === 0.S,
            "bypassed binary32 dyadic lane must have zero numeric fields"
          )
          assert(
            !FramedFloatingDomainBoundary.isFiniteNormal(
              beat.bypassBits(lane), binary32Parameters),
            "binary32 dyadic bypass lane must contain a non-finite-normal pattern"
          )
        }.otherwise {
          assert(
            beat.bypassBits(lane) === 0.U,
            "numeric binary32 dyadic lane must have zero bypass bits"
          )
          assert(
            decoded.canonical,
            "numeric binary32 dyadic lane must be a canonical finite-normal image"
          )
          assert(
            FramedFloatingDomainBoundary.isFiniteNormal(
              decoded.storedBits, binary32Parameters),
            "canonical binary32 dyadic lane must reconstruct a finite normal"
          )
        }
      }.otherwise {
        assert(
          !bypass && beat.coefficient(lane) === 0.S &&
            beat.binaryExponent(lane) === 0.S &&
            beat.bypassBits(lane) === 0.U,
          "inactive binary32 dyadic lanes and mask bits must be canonical zero"
        )
      }
    }
  }
}

/**
  * Exact framed conversion from the canonical binary32 domain split to unique
  * finite-normal dyadics while retaining every bypass word and lane position.
  */
class FramedBinary32ToCanonicalDyadic(val lanes: Int) extends Module {
  FramedBinary32Dyadic.requireLanes(lanes)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new FloatingDomainSplitBeat(ScalarFormat.binary32, lanes)))
    val out = Decoupled(new Binary32CanonicalDyadicBeat(lanes))
  })

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.nSamples := io.in.bits.nSamples
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd

  val outputMask = Wire(Vec(lanes, Bool()))
  for (lane <- 0 until lanes) {
    val active = lane.U < io.in.bits.nSamples
    val bypass = active && io.in.bits.bypassMask(lane)
    val numeric = active && !io.in.bits.bypassMask(lane)
    val encoded = Binary32CanonicalDyadic.encodeLane(
      io.in.bits.finiteNormalBits(lane))

    io.out.bits.coefficient(lane) :=
      Mux(numeric, encoded._1, 0.S(Binary32DyadicConstants.CoefficientBits.W))
    io.out.bits.binaryExponent(lane) :=
      Mux(numeric, encoded._2, 0.S(Binary32DyadicConstants.ExponentBits.W))
    io.out.bits.bypassBits(lane) :=
      Mux(bypass, io.in.bits.bypassBits(lane), 0.U)
    outputMask(lane) := bypass
  }
  io.out.bits.bypassMask := outputMask.asUInt

  when(io.in.fire) {
    FramedFloatingDomainBoundary.assertCanonicalSplit(
      io.in.bits,
      lanes,
      FloatingStoredPatternClassifier.requireParameters(ScalarFormat.binary32)
    )
  }
}

/**
  * Exact inverse for the canonical finite-normal dyadic image.
  *
  * This module deliberately does not round arbitrary dyadics to binary32.  A
  * later bounded-lossy inverse requires a separate checked nearest/ties-even
  * encoder and exact post-check.
  */
class FramedCanonicalDyadicToBinary32(val lanes: Int) extends Module {
  FramedBinary32Dyadic.requireLanes(lanes)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32CanonicalDyadicBeat(lanes)))
    val out = Decoupled(
      new FloatingDomainSplitBeat(ScalarFormat.binary32, lanes))
  })

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.nSamples := io.in.bits.nSamples
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd

  val outputMask = Wire(Vec(lanes, Bool()))
  for (lane <- 0 until lanes) {
    val active = lane.U < io.in.bits.nSamples
    val bypass = active && io.in.bits.bypassMask(lane)
    val numeric = active && !io.in.bits.bypassMask(lane)
    val decoded = Binary32CanonicalDyadic.decodeLane(
      io.in.bits.coefficient(lane), io.in.bits.binaryExponent(lane))

    io.out.bits.finiteNormalBits(lane) :=
      Mux(numeric, decoded.storedBits, 0.U)
    io.out.bits.bypassBits(lane) :=
      Mux(bypass, io.in.bits.bypassBits(lane), 0.U)
    outputMask(lane) := bypass
  }
  io.out.bits.bypassMask := outputMask.asUInt

  when(io.in.fire) {
    FramedBinary32Dyadic.assertCanonicalDyadic(io.in.bits, lanes)
  }
}

object EmitFramedBinary32ToCanonicalDyadicLanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedBinary32ToCanonicalDyadic(lanes = 4),
    Array(
      "--target-dir",
      "build/framed_binary32_to_canonical_dyadic_lanes4"
    )
  )
}

object EmitFramedCanonicalDyadicToBinary32Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedCanonicalDyadicToBinary32(lanes = 4),
    Array(
      "--target-dir",
      "build/framed_canonical_dyadic_to_binary32_lanes4"
    )
  )
}
