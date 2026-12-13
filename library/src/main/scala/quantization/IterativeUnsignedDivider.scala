/*
 * ReMoZ | quantization | IterativeAsymmetricUnsignedDivider, IterativeUnsignedDivider
 *
 * - Input: in (UnsignedDivisionRequest).
 * - Outputs: out (UnsignedDivisionResult), error (StreamStatus).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.StreamStatus

/** One unsigned division request. The divisor must be nonzero. */
class UnsignedDivisionRequest(val dataBits: Int) extends Bundle {
  require(dataBits >= 2 && dataBits <= 64)
  val dividend = UInt(dataBits.W)
  val divisor = UInt(dataBits.W)
}

/** Exact quotient and remainder for one unsigned division request. */
class UnsignedDivisionResult(val dataBits: Int) extends Bundle {
  require(dataBits >= 2 && dataBits <= 64)
  val quotient = UInt(dataBits.W)
  val remainder = UInt(dataBits.W)
}

/**
  * Reusable one-bit-per-cycle restoring unsigned divider.
  *
  * The baseline quantizers elaborate a runtime division as one long
  * combinational path. This module instead reserves one request, performs one
  * compare/subtract step per cycle, and holds the exact quotient/remainder
  * response stable under arbitrary output backpressure. Division by zero is
  * consumed as a one-cycle protocol error and never produces a result.
  */
class IterativeUnsignedDivider(val width: Int = 32) extends Module {
  require(width >= 2 && width <= 64)

  private val stepBits = log2Ceil(width)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new UnsignedDivisionRequest(width)))
    val out = Decoupled(new UnsignedDivisionResult(width))
    val error = Valid(StreamStatus())
  })

  val busyReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val dividendReg = Reg(UInt(width.W))
  val divisorReg = Reg(UInt(width.W))
  val quotientReg = RegInit(0.U(width.W))
  val remainderReg = RegInit(0.U((width + 1).W))
  val stepReg = RegInit(0.U(stepBits.W))
  val resultReg = Reg(new UnsignedDivisionResult(width))
  val errorValidReg = RegInit(false.B)

  io.in.ready := !busyReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation

  // Divide-by-zero is a terminal pulse for that request only. The unit is
  // ready for a clean request on the following cycle.
  errorValidReg := false.B

  when(io.out.fire) {
    resultValidReg := false.B
  }

  when(io.in.fire) {
    when(io.in.bits.divisor === 0.U) {
      errorValidReg := true.B
    }.otherwise {
      dividendReg := io.in.bits.dividend
      divisorReg := io.in.bits.divisor
      quotientReg := 0.U
      remainderReg := 0.U
      stepReg := 0.U
      busyReg := true.B
    }
  }

  // Shift-register recurrence: consume the next dividend MSB and append one
  // quotient bit. This removes the counter-driven bit mux and dynamic one-hot
  // quotient update from the divider's measured critical path.
  val shiftedRemainder =
    Cat(remainderReg(width - 1, 0), dividendReg(width - 1))
  val divisorWide = Cat(0.U(1.W), divisorReg)
  val subtracts = shiftedRemainder >= divisorWide
  val nextRemainder = Mux(
    subtracts,
    shiftedRemainder - divisorWide,
    shiftedRemainder
  )
  val nextQuotient =
    Cat(quotientReg(width - 2, 0), subtracts)

  when(busyReg) {
    dividendReg := Cat(dividendReg(width - 2, 0), 0.U(1.W))
    remainderReg := nextRemainder
    quotientReg := nextQuotient

    when(stepReg === (width - 1).U) {
      busyReg := false.B
      resultValidReg := true.B
      resultReg.quotient := nextQuotient
      resultReg.remainder := nextRemainder(width - 1, 0)
    }.otherwise {
      stepReg := stepReg + 1.U
    }
  }
}

/** Emits the reusable 32-bit iterative divider timing candidate. */
object EmitIterativeUnsignedDivider32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new IterativeUnsignedDivider(32),
    Array("--target-dir", "build/iterative_unsigned_divider_32")
  )
}

/** One unsigned division request with independently sized operands. */
class AsymmetricUnsignedDivisionRequest(
    val dividendBits: Int,
    val divisorBits: Int
) extends Bundle {
  require(dividendBits >= divisorBits)
  require(divisorBits >= 2)
  require(dividendBits <= 64)
  val dividend = UInt(dividendBits.W)
  val divisor = UInt(divisorBits.W)
}

/** Exact asymmetric quotient and remainder. */
class AsymmetricUnsignedDivisionResult(
    val dividendBits: Int,
    val divisorBits: Int
) extends Bundle {
  require(dividendBits >= divisorBits)
  require(divisorBits >= 2)
  require(dividendBits <= 64)
  val quotient = UInt(dividendBits.W)
  val remainder = UInt(divisorBits.W)
}

/**
  * Exact restoring divider for a wide dividend and a narrower divisor.
  *
  * The default quotient schedule advances by one dividend bit per cycle;
  * grouped schedules advance `quotientBitsPerCycle` bits. The live remainder
  * is only `divisorBits + 1` wide, with a schedule-sized comparison extension.
  * This is useful for fixed-point scaling such as a 64-bit product divided by
  * a runtime 32-bit coefficient. With the default schedule and disabled early
  * exits, latency matches [[IterativeUnsignedDivider]]. Optional exact early
  * exits reduce operand-dependent latency; all schedules retain the same
  * reserved request and stable-response backpressure contract.
  */
class IterativeAsymmetricUnsignedDivider(
    val dividendBits: Int = 64,
    val divisorBits: Int = 32,
    val quotientBitsPerCycle: Int = 1,
    val enableEarlyExit: Boolean = false
) extends Module {
  require(dividendBits >= divisorBits)
  require(divisorBits >= 2)
  require(dividendBits <= 64)
  require(quotientBitsPerCycle >= 1)
  require(
    dividendBits % quotientBitsPerCycle == 0,
    "quotientBitsPerCycle must divide dividendBits exactly"
  )
  require(
    quotientBitsPerCycle != 2 || dividendBits >= 3,
    "the two-bit quotient schedule requires dividendBits >= 3"
  )
  require(
    quotientBitsPerCycle != 3 || dividendBits >= 4,
    "the three-bit quotient schedule requires dividendBits >= 4"
  )

  private val iterationCount = dividendBits / quotientBitsPerCycle
  private val stepBits = math.max(1, log2Ceil(iterationCount))

  val io = IO(new Bundle {
    val in = Flipped(
      Decoupled(
        new AsymmetricUnsignedDivisionRequest(dividendBits, divisorBits)
      )
    )
    val out = Decoupled(
      new AsymmetricUnsignedDivisionResult(dividendBits, divisorBits)
    )
    val error = Valid(StreamStatus())
  })

  val busyReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val dividendReg = Reg(UInt(dividendBits.W))
  val divisorReg = Reg(UInt(divisorBits.W))
  val quotientReg = RegInit(0.U(dividendBits.W))
  val remainderReg = RegInit(0.U((divisorBits + 1).W))
  val stepReg = RegInit(0.U(stepBits.W))
  val resultReg = Reg(
    new AsymmetricUnsignedDivisionResult(dividendBits, divisorBits)
  )
  val errorValidReg = RegInit(false.B)

  io.in.ready := !busyReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorValidReg := false.B

  when(io.out.fire) {
    resultValidReg := false.B
  }

  when(io.in.fire) {
    when(io.in.bits.divisor === 0.U) {
      errorValidReg := true.B
    }.otherwise {
      dividendReg := io.in.bits.dividend
      divisorReg := io.in.bits.divisor
      quotientReg := 0.U
      remainderReg := 0.U
      stepReg := 0.U
      busyReg := true.B
      // Optional exact arithmetic identities apply to both quotient schedules.
      // The default intentionally preserves the retained fixed-iteration design.
      // A fast result occupies the same stable response slot as an iterated one;
      // no new request can overtake a held result.
      if (enableEarlyExit) {
        val numerator = io.in.bits.dividend
        val denominator = io.in.bits.divisor
        val denominatorMask = denominator - 1.U
        val powerOfTwo = (denominator & denominatorMask) === 0.U
        when(numerator <= denominator) {
          resultReg.quotient := Mux(numerator === denominator, 1.U, 0.U)
          resultReg.remainder := Mux(numerator === denominator, 0.U, numerator)
          resultValidReg := true.B
          busyReg := false.B
        }.elsewhen(powerOfTwo) {
          resultReg.quotient := numerator >> PriorityEncoder(denominator)
          resultReg.remainder := numerator & denominatorMask
          resultValidReg := true.B
          busyReg := false.B
        }
      }
    }
  }

  // The two- and three-bit candidates use one radix-4/radix-8 digit-selection
  // step instead of cascading restoring subtracts. Other compile-time
  // schedules retain the generic restoring recurrence, including the frozen
  // one-bit baseline.
  val (advancedDividend, advancedRemainder, advancedQuotient) =
    if (quotientBitsPerCycle == 2) {
      val shiftedRemainder = Cat(
        remainderReg(divisorBits - 1, 0),
        dividendReg(dividendBits - 1, dividendBits - 2)
      )
      val divisorOnce = Cat(0.U(2.W), divisorReg)
      val divisorTwice = Cat(0.U(1.W), divisorReg, 0.U(1.W))
      val divisorThrice = divisorOnce + divisorTwice
      val quotientDigit = Mux(
        shiftedRemainder >= divisorThrice,
        3.U(2.W),
        Mux(
          shiftedRemainder >= divisorTwice,
          2.U(2.W),
          Mux(shiftedRemainder >= divisorOnce, 1.U(2.W), 0.U(2.W))
        )
      )
      val selectedMultiple = Mux(
        quotientDigit === 3.U,
        divisorThrice,
        Mux(
          quotientDigit === 2.U,
          divisorTwice,
          Mux(
            quotientDigit === 1.U,
            divisorOnce,
            0.U((divisorBits + 2).W)
          )
        )
      )
      val nextRemainder = shiftedRemainder - selectedMultiple
      val nextQuotient =
        Cat(quotientReg(dividendBits - 3, 0), quotientDigit)
      val nextDividend =
        Cat(dividendReg(dividendBits - 3, 0), 0.U(2.W))
      (nextDividend, nextRemainder, nextQuotient)
    } else if (quotientBitsPerCycle == 3) {
      // A radix-8 digit is selected from seven parallel thresholds. The
      // balanced muxes avoid a three-subtract combinational recurrence.
      val shiftedRemainder = Cat(
        remainderReg(divisorBits - 1, 0),
        dividendReg(dividendBits - 1, dividendBits - 3)
      )
      val divisorOnce = Cat(0.U(3.W), divisorReg)
      val divisorTwice = Cat(0.U(2.W), divisorReg, 0.U(1.W))
      val divisorFour = Cat(0.U(1.W), divisorReg, 0.U(2.W))
      val divisorThree = divisorOnce + divisorTwice
      val divisorFive = divisorFour + divisorOnce
      val divisorSix = divisorFour + divisorTwice
      val divisorSeven = divisorFour + divisorThree

      val ge1 = shiftedRemainder >= divisorOnce
      val ge2 = shiftedRemainder >= divisorTwice
      val ge3 = shiftedRemainder >= divisorThree
      val ge4 = shiftedRemainder >= divisorFour
      val ge5 = shiftedRemainder >= divisorFive
      val ge6 = shiftedRemainder >= divisorSix
      val ge7 = shiftedRemainder >= divisorSeven
      val quotientDigit = Cat(
        ge4,
        Mux(ge4, ge6, ge2),
        Mux(
          ge4,
          Mux(ge6, ge7, ge5),
          Mux(ge2, ge3, ge1)
        )
      )

      val lowMultiple = Mux(
        ge2,
        Mux(ge3, divisorThree, divisorTwice),
        Mux(ge1, divisorOnce, 0.U((divisorBits + 3).W))
      )
      val highMultiple = Mux(
        ge6,
        Mux(ge7, divisorSeven, divisorSix),
        Mux(ge5, divisorFive, divisorFour)
      )
      val selectedMultiple = Mux(ge4, highMultiple, lowMultiple)
      val nextRemainder = shiftedRemainder - selectedMultiple
      val nextQuotient =
        Cat(quotientReg(dividendBits - 4, 0), quotientDigit)
      val nextDividend =
        Cat(dividendReg(dividendBits - 4, 0), 0.U(3.W))
      (nextDividend, nextRemainder, nextQuotient)
    } else {
      var candidateDividend: UInt = dividendReg
      var candidateRemainder: UInt = remainderReg
      var candidateQuotient: UInt = quotientReg
      val divisorWide = Cat(0.U(1.W), divisorReg)
      for (_ <- 0 until quotientBitsPerCycle) {
        val shiftedRemainder = Cat(
          candidateRemainder(divisorBits - 1, 0),
          candidateDividend(dividendBits - 1)
        )
        val subtracts = shiftedRemainder >= divisorWide
        candidateRemainder = Mux(
          subtracts,
          shiftedRemainder - divisorWide,
          shiftedRemainder
        )
        candidateQuotient =
          Cat(candidateQuotient(dividendBits - 2, 0), subtracts)
        candidateDividend =
          Cat(candidateDividend(dividendBits - 2, 0), 0.U(1.W))
      }
      (candidateDividend, candidateRemainder, candidateQuotient)
    }

  when(busyReg) {
    dividendReg := advancedDividend
    remainderReg := advancedRemainder
    quotientReg := advancedQuotient

    when(stepReg === (iterationCount - 1).U) {
      busyReg := false.B
      resultValidReg := true.B
      resultReg.quotient := advancedQuotient
      resultReg.remainder := advancedRemainder(divisorBits - 1, 0)
    }.otherwise {
      stepReg := stepReg + 1.U
    }
  }
}

/** Emits the reusable exact 64-by-32 asymmetric divider candidate. */
object EmitIterativeAsymmetricUnsignedDivider64By32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new IterativeAsymmetricUnsignedDivider(64, 32),
    Array(
      "--target-dir",
      "build/iterative_asymmetric_unsigned_divider_64_by_32"
    )
  )
}

/** Emits the four-quotient-bit exact 64-by-32 throughput candidate. */
object EmitIterativeAsymmetricUnsignedDivider64By32FourBitsPerCycle
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new IterativeAsymmetricUnsignedDivider(64, 32, 4),
    Array(
      "--target-dir",
      "build/iterative_asymmetric_unsigned_divider_64_by_32_four_bits"
    )
  )
}

/** Emits the two-quotient-bit exact 64-by-32 throughput candidate. */
object EmitIterativeAsymmetricUnsignedDivider64By32TwoBitsPerCycle
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new IterativeAsymmetricUnsignedDivider(64, 32, 2),
    Array(
      "--target-dir",
      "build/iterative_asymmetric_unsigned_divider_64_by_32_two_bits"
    )
  )
}
