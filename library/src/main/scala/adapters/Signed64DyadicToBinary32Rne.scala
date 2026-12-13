/*
 * ReMoZ | adapters | Signed64DyadicToBinary32Rne
 *
 * - Input: in (Signed64DyadicToBinary32RneRequest).
 * - Output: out (Signed64DyadicToBinary32RneResult).
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._

/** Non-NaN IEEE class of an exact signed-dyadic binary32 conversion. */
object Binary32RneClassification extends ChiselEnum {
  val Zero, Subnormal, FiniteNormal, Infinity = Value
}

/** One exact value `coefficient * 2^scale`. */
final class Signed64DyadicToBinary32RneRequest extends Bundle {
  val coefficient = SInt(64.W)
  val scale = SInt(9.W)
}

/** Stored binary32 result plus the class needed by a proof-gated parent. */
final class Signed64DyadicToBinary32RneResult extends Bundle {
  val storedBits = UInt(32.W)
  val classification = Binary32RneClassification()
}

private final class Signed64DyadicRneMagnitudeStage extends Bundle {
  val negative = Bool()
  val magnitude = UInt(64.W)
  val scale = SInt(9.W)
  val isZero = Bool()
}

private final class Signed64DyadicRneMetadataStage extends Bundle {
  val negative = Bool()
  val magnitude = UInt(64.W)
  val isZero = Bool()
  val highestBit = UInt(7.W)
  val valueExponent = SInt(12.W)
  val quantumShift = SInt(12.W)
}

private final class Signed64DyadicRneShiftStage extends Bundle {
  val negative = Bool()
  val isZero = Bool()
  val valueExponent = SInt(12.W)

  val normalNeedsRight = Bool()
  val normalQuotient = UInt(64.W)
  val normalRemainder = UInt(64.W)
  val normalHalfway = UInt(64.W)
  val normalShiftedLeft = UInt(24.W)

  val subnormalLeftValid = Bool()
  val subnormalRightValid = Bool()
  val subnormalShiftedLeft = UInt(25.W)
  val subnormalQuotient = UInt(64.W)
  val subnormalRemainder = UInt(64.W)
  val subnormalHalfway = UInt(64.W)
}

private final class Signed64DyadicRneRoundedStage extends Bundle {
  val negative = Bool()
  val isZero = Bool()
  val valueExponent = SInt(12.W)
  val roundedExponent = SInt(12.W)
  val normalBits = UInt(32.W)
  val units = UInt(25.W)
}

private[adapters] object Signed64DyadicToBinary32RneArithmetic {
  /** Unsigned magnitude of a two's-complement value, including -2^63. */
  def magnitude(value: SInt): UInt = {
    val bits = value.asUInt
    Mux(value < 0.S, (~bits).asUInt + 1.U, bits)
  }

  /**
    * Exact right-shift components for an amount in [1, 63].
    *
    * Quotient, remainder, and halfway are registered before comparison and
    * increment. This deliberately avoids the old quotient -> restored value
    * -> subtract -> compare -> increment chain in one clock.
    */
  def roundRightParts(value: UInt, amount: UInt): (UInt, UInt, UInt) = {
    val one = 1.U(64.W)
    val quotient = value >> amount
    val lowerMask = ((one << amount)(63, 0) - 1.U)(63, 0)
    val remainder = value & lowerMask
    val halfway = (one << (amount - 1.U))(63, 0)
    (quotient, remainder, halfway)
  }
}

/**
  * Exact integer-only `signed64 * 2^signed9` to IEEE binary32 conversion.
  *
  * The converter implements round-to-nearest/ties-to-even across the complete
  * signed-nine-bit scale range. Overflow becomes signed infinity; underflow
  * may become a subnormal or signed zero.
  *
  * Six globally stalled register stages make the arithmetic path explicit for
  * composition in a larger design. The pipeline accepts one request per clock
  * while its output can advance, retains every in-flight request when the
  * output is backpressured, and can retire one result while accepting a new
  * request in the same clock. No combinational input-to-result timing path is
  * hidden by an out-of-context interface constraint.
  */
class Signed64DyadicToBinary32Rne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Signed64DyadicToBinary32RneRequest))
    val out = Decoupled(new Signed64DyadicToBinary32RneResult)
  })

  private val requestReg = Reg(new Signed64DyadicToBinary32RneRequest)
  private val requestValidReg = RegInit(false.B)
  private val magnitudeReg = Reg(new Signed64DyadicRneMagnitudeStage)
  private val magnitudeValidReg = RegInit(false.B)
  private val metadataReg = Reg(new Signed64DyadicRneMetadataStage)
  private val metadataValidReg = RegInit(false.B)
  private val shiftReg = Reg(new Signed64DyadicRneShiftStage)
  private val shiftValidReg = RegInit(false.B)
  private val roundedReg = Reg(new Signed64DyadicRneRoundedStage)
  private val roundedValidReg = RegInit(false.B)
  private val resultReg = Reg(new Signed64DyadicToBinary32RneResult)
  private val resultValidReg = RegInit(false.B)

  // A blocked result freezes every reserved stage. This provides a short,
  // explicit ready path and keeps all data/valid associations stable.
  private val advance = !resultValidReg || io.out.ready
  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  private val requestMagnitude =
    Signed64DyadicToBinary32RneArithmetic.magnitude(requestReg.coefficient)

  private val leadingZeros = PriorityEncoder(Reverse(magnitudeReg.magnitude))
  private val highestBit = 63.U(7.W) - leadingZeros.pad(7)
  private val valueExponent =
    magnitudeReg.scale.pad(12) + highestBit.pad(12).asSInt
  private val quantumShift = magnitudeReg.scale.pad(12) + 149.S(12.W)

  // Normal-domain rounding retains 24 significand bits. Clamp the otherwise
  // unused shift directions to legal values so every registered arithmetic
  // input has a bounded, explicit domain.
  private val normalNeedsRight = metadataReg.highestBit > 23.U
  private val normalRightAmount = Mux(
    normalNeedsRight,
    (metadataReg.highestBit - 23.U)(5, 0),
    1.U(6.W)
  )
  private val normalLeftAmount = Mux(
    normalNeedsRight,
    0.U(6.W),
    (23.U(7.W) - metadataReg.highestBit)(5, 0)
  )
  private val normalParts =
    Signed64DyadicToBinary32RneArithmetic.roundRightParts(
      metadataReg.magnitude,
      normalRightAmount
    )
  private val normalShiftedLeft =
    (metadataReg.magnitude << normalLeftAmount)(23, 0)

  // Subnormal values are expressed in exact units of 2^-149. A discard of 64
  // or more always rounds UInt64 to signed zero, including the exact discard-64
  // tie. Only the legal [1,63] interval enters the registered round parts.
  private val discardSigned = -metadataReg.quantumShift
  private val subnormalLeftValid = metadataReg.quantumShift >= 0.S
  private val subnormalRightValid = metadataReg.quantumShift < 0.S &&
    discardSigned < 64.S
  private val subnormalRightAmount = Mux(
    subnormalRightValid,
    discardSigned.asUInt(5, 0),
    1.U(6.W)
  )
  private val subnormalParts =
    Signed64DyadicToBinary32RneArithmetic.roundRightParts(
      metadataReg.magnitude,
      subnormalRightAmount
    )
  private val subnormalShiftedLeft =
    (metadataReg.magnitude << metadataReg.quantumShift.asUInt(4, 0))(24, 0)

  private val normalRoundUp =
    shiftReg.normalRemainder > shiftReg.normalHalfway ||
      (shiftReg.normalRemainder === shiftReg.normalHalfway &&
        shiftReg.normalQuotient(0))
  private val normalRounded = shiftReg.normalQuotient +& normalRoundUp
  private val significand25 = Mux(
    shiftReg.normalNeedsRight,
    normalRounded(24, 0),
    Cat(0.U(1.W), shiftReg.normalShiftedLeft)
  )
  private val carry = significand25(24)
  private val significand24 = Mux(
    carry,
    significand25(24, 1),
    significand25(23, 0)
  )
  private val roundedExponent =
    shiftReg.valueExponent + Mux(carry, 1.S(12.W), 0.S(12.W))
  private val biasedExponent = roundedExponent + 127.S(12.W)
  private val normalBits = Cat(
    shiftReg.negative,
    biasedExponent.asUInt(7, 0),
    significand24(22, 0)
  )

  private val subnormalRoundUp =
    shiftReg.subnormalRemainder > shiftReg.subnormalHalfway ||
      (shiftReg.subnormalRemainder === shiftReg.subnormalHalfway &&
        shiftReg.subnormalQuotient(0))
  private val subnormalRounded =
    shiftReg.subnormalQuotient +& subnormalRoundUp
  private val roundedUnits = Mux(
    shiftReg.subnormalLeftValid,
    shiftReg.subnormalShiftedLeft,
    Mux(
      shiftReg.subnormalRightValid,
      subnormalRounded(24, 0),
      0.U(25.W)
    )
  )

  private val unitsZero = roundedReg.units === 0.U
  private val unitsMinimumNormal = roundedReg.units(23)
  private val subnormalBits = Mux(
    unitsZero,
    Cat(roundedReg.negative, 0.U(31.W)),
    Mux(
      unitsMinimumNormal,
      Cat(roundedReg.negative, 1.U(8.W), 0.U(23.W)),
      Cat(roundedReg.negative, 0.U(8.W), roundedReg.units(22, 0))
    )
  )
  private val computed = Wire(new Signed64DyadicToBinary32RneResult)
  computed.storedBits := 0.U
  computed.classification := Binary32RneClassification.Zero
  when(!roundedReg.isZero) {
    when(roundedReg.valueExponent < -126.S) {
      computed.storedBits := subnormalBits
      computed.classification := Mux(
        unitsZero,
        Binary32RneClassification.Zero,
        Mux(
          unitsMinimumNormal,
          Binary32RneClassification.FiniteNormal,
          Binary32RneClassification.Subnormal
        )
      )
    }.elsewhen(roundedReg.roundedExponent > 127.S) {
      computed.storedBits :=
        Cat(roundedReg.negative, 255.U(8.W), 0.U(23.W))
      computed.classification := Binary32RneClassification.Infinity
    }.otherwise {
      computed.storedBits := roundedReg.normalBits
      computed.classification := Binary32RneClassification.FiniteNormal
    }
  }

  when(advance) {
    resultValidReg := roundedValidReg
    when(roundedValidReg) {
      resultReg := computed
    }

    roundedValidReg := shiftValidReg
    when(shiftValidReg) {
      roundedReg.negative := shiftReg.negative
      roundedReg.isZero := shiftReg.isZero
      roundedReg.valueExponent := shiftReg.valueExponent
      roundedReg.roundedExponent := roundedExponent
      roundedReg.normalBits := normalBits
      roundedReg.units := roundedUnits
    }

    shiftValidReg := metadataValidReg
    when(metadataValidReg) {
      shiftReg.negative := metadataReg.negative
      shiftReg.isZero := metadataReg.isZero
      shiftReg.valueExponent := metadataReg.valueExponent
      shiftReg.normalNeedsRight := normalNeedsRight
      shiftReg.normalQuotient := normalParts._1
      shiftReg.normalRemainder := normalParts._2
      shiftReg.normalHalfway := normalParts._3
      shiftReg.normalShiftedLeft := normalShiftedLeft
      shiftReg.subnormalLeftValid := subnormalLeftValid
      shiftReg.subnormalRightValid := subnormalRightValid
      shiftReg.subnormalShiftedLeft := subnormalShiftedLeft
      shiftReg.subnormalQuotient := subnormalParts._1
      shiftReg.subnormalRemainder := subnormalParts._2
      shiftReg.subnormalHalfway := subnormalParts._3
    }

    metadataValidReg := magnitudeValidReg
    when(magnitudeValidReg) {
      metadataReg.negative := magnitudeReg.negative
      metadataReg.magnitude := magnitudeReg.magnitude
      metadataReg.isZero := magnitudeReg.isZero
      metadataReg.highestBit := highestBit
      metadataReg.valueExponent := valueExponent
      metadataReg.quantumShift := quantumShift
    }

    magnitudeValidReg := requestValidReg
    when(requestValidReg) {
      magnitudeReg.negative := requestReg.coefficient < 0.S
      magnitudeReg.magnitude := requestMagnitude
      magnitudeReg.scale := requestReg.scale
      magnitudeReg.isZero := requestMagnitude === 0.U
    }

    requestValidReg := io.in.valid
    when(io.in.valid) {
      requestReg := io.in.bits
    }
  }

  when(roundedValidReg && roundedReg.valueExponent < -126.S) {
    assert(
      roundedReg.units <= (BigInt(1) << 23).U,
      "subnormal RNE exceeded the minimum-normal boundary"
    )
  }
}

object EmitSigned64DyadicToBinary32Rne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Signed64DyadicToBinary32Rne,
    Array(
      "--target-dir",
      "build/signed64_dyadic_to_binary32_rne"
    )
  )
}
