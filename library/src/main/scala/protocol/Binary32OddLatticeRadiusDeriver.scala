/*
 * ReMoZ | protocol | Binary32OddLatticeRadiusDeriver
 *
 * - Input: in (Binary32OddLatticeRadiusRequest).
 * - Output: out (Binary32OddLatticeRadiusResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.{Cat, Decoupled, PriorityEncoder, Reverse}
import modularhwcomp.protocol.Binary32DyadicConstants

/** One checked positive-E/block-scale lattice request. */
final class Binary32OddLatticeRadiusRequest extends Bundle {
  /** Canonical positive odd E coefficient; 25 bits retain its sign check. */
  val coefficient = SInt(Binary32DyadicConstants.CoefficientBits.W)
  val binaryExponent = SInt(Binary32DyadicConstants.ExponentBits.W)
  val blockScale = SInt(Binary32DyadicConstants.ExponentBits.W)
}

/**
  * One atomic radius/odd-step result.
  *
  * `metadataValid=false` identifies a malformed canonical-dyadic request.
  * `metadataValid=true && capacityAvailable=false` identifies a valid request
  * whose exact radius does not fit UInt63.  Numeric fields are canonical zero
  * for both failure classes.
  */
final class Binary32OddLatticeRadiusResult extends Bundle {
  val metadataValid = Bool()
  val capacityAvailable = Bool()
  val radius = UInt(63.W)
  val step = UInt(64.W)
}

/**
  * Derives the integer lattice radius and its corresponding odd step.
  *
  * For canonical positive `E = coefficient * 2^binaryExponent` and a block
  * lattice quantum `2^blockScale`, this module computes
  *
  *   radius = floor(E / 2^blockScale)
  *   step   = 2*radius + 1.
  *
  * With `d = binaryExponent - blockScale`, nonnegative d is an exact checked
  * left shift into UInt63.  Negative d is a truncating right shift; shifts of
  * 24 or more necessarily produce zero because a valid coefficient occupies
  * at most 24 magnitude bits.  The datapath is integer-only and introduces no
  * floating-point operation, rounding mode, saturation, or default E.
  *
  * One registered result is held stable under backpressure.  An unstalled
  * result can be retired and replaced by a new accepted request in one cycle.
  */
class Binary32OddLatticeRadiusDeriver extends Module {
  private val MinimumBinaryExponent = -149
  private val MaximumBinaryExponent = 127
  private val MaximumCoefficient = (BigInt(1) << 24) - 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32OddLatticeRadiusRequest))
    val out = Decoupled(new Binary32OddLatticeRadiusResult)
  })

  private val resultReg = RegInit(0.U.asTypeOf(
    new Binary32OddLatticeRadiusResult))
  private val resultValidReg = RegInit(false.B)

  io.in.ready := !resultValidReg || io.out.ready
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  private val coefficientBits = io.in.bits.coefficient.asUInt
  private val coefficientMagnitude = coefficientBits(23, 0)
  private val coefficientPositive = io.in.bits.coefficient > 0.S
  private val coefficientInRange = !coefficientBits(24) &&
    coefficientMagnitude.orR &&
    coefficientMagnitude <= MaximumCoefficient.U
  private val coefficientCanonical = coefficientPositive &&
    coefficientInRange && coefficientMagnitude(0)

  private val exponentInRange =
    io.in.bits.binaryExponent >= MinimumBinaryExponent.S(9.W) &&
      io.in.bits.binaryExponent <= MaximumBinaryExponent.S(9.W)
  private val scaleInRange =
    io.in.bits.blockScale >= MinimumBinaryExponent.S(9.W) &&
      io.in.bits.blockScale <= MaximumBinaryExponent.S(9.W)

  // A canonical odd coefficient carries no redundant power of two.  Its
  // highest set bit plus binaryExponent is the represented value exponent;
  // values above 127 are not finite binary32 metadata even when both fields
  // separately fit their physical widths.
  private val leadingZeros = PriorityEncoder(Reverse(coefficientMagnitude))
  private val highestBit = 23.U(5.W) - leadingZeros
  private val representedExponent =
    io.in.bits.binaryExponent.pad(11) + highestBit.pad(11).asSInt
  private val representedValueInRange =
    representedExponent <= MaximumBinaryExponent.S(11.W)

  private val metadataValid = coefficientCanonical && exponentInRange &&
    scaleInRange && representedValueInRange

  private val exponentDifference =
    io.in.bits.binaryExponent.pad(11) - io.in.bits.blockScale.pad(11)
  private val nonnegativeDifference = exponentDifference >= 0.S

  // Only the low six bits participate after proving d < 63.  This keeps the
  // synthesized dynamic-left-shift width bounded instead of allowing the full
  // signed metadata width to create an enormous speculative barrel result.
  private val leftShift = exponentDifference.asUInt(5, 0)
  private val leftShiftInRange = exponentDifference < 63.S
  private val coefficient63 = coefficientMagnitude.pad(63)
  // For a positive coefficient, the checked left shift fits UInt63 exactly
  // when its highest occupied bit plus d is at most bit 62.  Expressing the
  // proof this way is equivalent to coefficient <= (UInt63Max >> d), but it
  // avoids synthesizing a 63-bit variable right shifter followed by a wide
  // comparator on the capacity-control path.
  private val shiftedHighestBit =
    highestBit.pad(12) + exponentDifference.asUInt.pad(12)
  private val leftCapacity = nonnegativeDifference && leftShiftInRange &&
    shiftedHighestBit <= 62.U
  private val leftRadius = (coefficient63 << leftShift)(62, 0)

  private val rightShiftSigned = -exponentDifference
  private val rightShiftAtLeastWidth = rightShiftSigned >= 24.S
  private val rightShift = rightShiftSigned.asUInt(4, 0)
  private val rightRadius = Mux(
    rightShiftAtLeastWidth,
    0.U(63.W),
    coefficient63 >> rightShift
  )

  private val arithmeticCapacity = Mux(
    nonnegativeDifference,
    leftCapacity,
    true.B
  )
  private val capacityAvailable = metadataValid && arithmeticCapacity
  private val radiusCandidate = Mux(
    nonnegativeDifference,
    leftRadius,
    rightRadius
  )

  private val computed = Wire(new Binary32OddLatticeRadiusResult)
  computed.metadataValid := metadataValid
  computed.capacityAvailable := capacityAvailable
  computed.radius := Mux(capacityAvailable, radiusCandidate, 0.U)
  computed.step := Mux(
    capacityAvailable,
    Cat(radiusCandidate, 1.U(1.W)),
    0.U
  )

  when(io.out.fire) {
    resultValidReg := false.B
  }
  when(io.in.fire) {
    resultReg := computed
    resultValidReg := true.B
    when(capacityAvailable) {
      assert(computed.step.orR, "successful odd lattice step must be nonzero")
      assert(computed.step(0), "successful odd lattice step must be odd")
    }.otherwise {
      assert(
        computed.radius === 0.U && computed.step === 0.U,
        "failed lattice derivation must publish canonical-zero numeric fields"
      )
    }
  }
}

object EmitBinary32OddLatticeRadiusDeriver extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeRadiusDeriver,
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_radius_deriver"
    )
  )
}
