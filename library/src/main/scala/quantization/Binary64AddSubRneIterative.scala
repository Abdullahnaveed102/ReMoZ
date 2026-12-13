/*
 * ReMoZ | quantization | Binary64AddSubRneIterative
 *
 * - Input: in (Binary64AddSubRneRequest).
 * - Output: out (Binary64AddSubRneResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._

/** One binary64 addition/subtraction request using raw IEEE stored words. */
final class Binary64AddSubRneRequest extends Bundle {
  val lhsBits = UInt(64.W)
  val rhsBits = UInt(64.W)
  val subtract = Bool()
}

/** Correctly rounded binary64 result and the five standard IEEE flags. */
final class Binary64AddSubRneResult extends Bundle {
  val storedBits = UInt(64.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Portable multi-cycle IEEE-binary64 add/subtract service.
  *
  * Classification, alignment, magnitude arithmetic, normalization, and
  * nearest-even rounding are separate registered states. The implementation
  * preserves gradual subnormals and signed zero, propagates infinities,
  * canonicalizes quiet NaN output, and reports invalid/overflow/underflow/
  * inexact conditions in the standard five-bit library field. It owns one
  * request at a time and retains a completed result under arbitrary sink
  * backpressure.
  *
  * SPERR uses this generic service to reproduce its binary64 mean
  * accumulation and lifting arithmetic. The primitive itself is codec-free:
  * it defines no transform, prediction, quantization, or error-bound policy.
  */
class Binary64AddSubRneIterative extends Module {
  private object State extends ChiselEnum {
    val Idle, Classify, Align, AddMagnitudes, CountNormalization,
        ShiftNormalization, RoundPack, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64AddSubRneRequest))
    val out = Decoupled(new Binary64AddSubRneResult)
  })

  private val stateReg = RegInit(Idle)
  private val lhsReg = Reg(UInt(64.W))
  private val rhsReg = Reg(UInt(64.W))
  private val subtractReg = Reg(Bool())

  private val largerSigReg = Reg(UInt(53.W))
  private val smallerSigReg = Reg(UInt(53.W))
  private val largerExpReg = Reg(UInt(11.W))
  private val smallerExpReg = Reg(UInt(11.W))
  private val resultSignReg = Reg(Bool())
  private val sameSignReg = Reg(Bool())

  private val largerExtendedReg = Reg(UInt(56.W))
  private val smallerAlignedReg = Reg(UInt(56.W))
  private val magnitudeReg = Reg(UInt(57.W))
  private val normalizationShiftReg = Reg(UInt(6.W))
  private val normalizedReg = Reg(UInt(56.W))
  private val normalizedExpReg = Reg(UInt(12.W))
  private val resultReg = Reg(new Binary64AddSubRneResult)

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def publish(storedBits: UInt, exceptionFlags: UInt): Unit = {
    resultReg.storedBits := storedBits
    resultReg.exceptionFlags := exceptionFlags
    stateReg := Result
  }

  when(io.in.fire) {
    lhsReg := io.in.bits.lhsBits
    rhsReg := io.in.bits.rhsBits
    subtractReg := io.in.bits.subtract
    stateReg := Classify
  }

  when(stateReg === Classify) {
    val signA = lhsReg(63)
    val signB = rhsReg(63) ^ subtractReg
    val expA = lhsReg(62, 52)
    val expB = rhsReg(62, 52)
    val fracA = lhsReg(51, 0)
    val fracB = rhsReg(51, 0)
    val nanA = expA.andR && fracA.orR
    val nanB = expB.andR && fracB.orR
    val signalingNaNA = nanA && !fracA(51)
    val signalingNaNB = nanB && !fracB(51)
    val infinityA = expA.andR && !fracA.orR
    val infinityB = expB.andR && !fracB.orR
    val zeroA = !expA.orR && !fracA.orR
    val zeroB = !expB.orR && !fracB.orR
    val invalidInfinity = infinityA && infinityB && (signA =/= signB)
    val invalid = signalingNaNA || signalingNaNB || invalidInfinity

    val effectiveBitsB = Cat(signB, rhsReg(62, 0))
    val infinityBitsA = Cat(signA, Fill(11, 1.U(1.W)), 0.U(52.W))
    val infinityBitsB = Cat(signB, Fill(11, 1.U(1.W)), 0.U(52.W))

    when(nanA || nanB || invalidInfinity) {
      publish("h7ff8000000000000".U, Cat(invalid, 0.U(4.W)))
    }.elsewhen(infinityA) {
      publish(infinityBitsA, 0.U)
    }.elsewhen(infinityB) {
      publish(infinityBitsB, 0.U)
    }.elsewhen(zeroA && zeroB) {
      publish(Cat(signA && signB, 0.U(63.W)), 0.U)
    }.elsewhen(zeroA) {
      publish(effectiveBitsB, 0.U)
    }.elsewhen(zeroB) {
      publish(lhsReg, 0.U)
    }.otherwise {
      val effectiveExpA = Mux(expA === 0.U, 1.U(11.W), expA)
      val effectiveExpB = Mux(expB === 0.U, 1.U(11.W), expB)
      val sigA = Cat(expA =/= 0.U, fracA)
      val sigB = Cat(expB =/= 0.U, fracB)
      val aIsLarger = (effectiveExpA > effectiveExpB) ||
        ((effectiveExpA === effectiveExpB) && (sigA >= sigB))

      largerSigReg := Mux(aIsLarger, sigA, sigB)
      smallerSigReg := Mux(aIsLarger, sigB, sigA)
      largerExpReg := Mux(aIsLarger, effectiveExpA, effectiveExpB)
      smallerExpReg := Mux(aIsLarger, effectiveExpB, effectiveExpA)
      resultSignReg := Mux(aIsLarger, signA, signB)
      sameSignReg := signA === signB
      stateReg := Align
    }
  }

  when(stateReg === Align) {
    val exponentDifference = largerExpReg - smallerExpReg
    val largerExtended = Cat(largerSigReg, 0.U(3.W))
    val smallerExtended = Cat(smallerSigReg, 0.U(3.W))
    val boundedShift = exponentDifference(5, 0)
    val shifted = smallerExtended >> boundedShift
    val discarded = VecInit((0 until 56).map { bit =>
      smallerExtended(bit) && exponentDifference > bit.U
    }).asUInt.orR
    val shiftedWithSticky = Cat(
      shifted(55, 1),
      shifted(0) || discarded
    )
    val completelyShifted = Mux(
      smallerExtended.orR, 1.U(56.W), 0.U(56.W))

    largerExtendedReg := largerExtended
    smallerAlignedReg := Mux(
      exponentDifference >= 56.U,
      completelyShifted,
      shiftedWithSticky
    )
    stateReg := AddMagnitudes
  }

  when(stateReg === AddMagnitudes) {
    val larger = Cat(0.U(1.W), largerExtendedReg)
    val smaller = Cat(0.U(1.W), smallerAlignedReg)
    magnitudeReg := Mux(sameSignReg, larger + smaller, larger - smaller)
    stateReg := CountNormalization
  }

  when(stateReg === CountNormalization) {
    when(!magnitudeReg.orR) {
      publish(0.U, 0.U)
    }.elsewhen(sameSignReg && magnitudeReg(56)) {
      normalizedReg := Cat(
        magnitudeReg(56, 2),
        magnitudeReg(1) || magnitudeReg(0)
      )
      normalizedExpReg := largerExpReg + 1.U
      stateReg := RoundPack
    }.otherwise {
      val leadingZeros = PriorityEncoder(Reverse(magnitudeReg(55, 0)))
      val exponentLimitedShift = Mux(
        largerExpReg <= leadingZeros,
        largerExpReg - 1.U,
        leadingZeros
      )
      normalizationShiftReg := exponentLimitedShift(5, 0)
      normalizedExpReg := largerExpReg - exponentLimitedShift
      stateReg := ShiftNormalization
    }
  }

  when(stateReg === ShiftNormalization) {
    val shifted = magnitudeReg(55, 0) << normalizationShiftReg
    normalizedReg := shifted(55, 0)
    stateReg := RoundPack
  }

  when(stateReg === RoundPack) {
    val retained = normalizedReg(55, 3)
    val discarded = normalizedReg(2, 0)
    val roundUp = normalizedReg(2) &&
      (normalizedReg(1) || normalizedReg(0) || retained(0))
    val roundedWide = Cat(0.U(1.W), retained) + roundUp
    val roundedCarry = roundedWide(53)
    val rounded = Mux(roundedCarry, roundedWide(53, 1), roundedWide(52, 0))
    val exponentAfterRounding = normalizedExpReg + roundedCarry
    val overflow = exponentAfterRounding >= 2047.U
    val subnormal = exponentAfterRounding === 1.U && !rounded(52)
    val exponentField = Mux(
      subnormal, 0.U(11.W), exponentAfterRounding(10, 0))
    val inexact = discarded.orR
    val underflow = subnormal && inexact
    val finiteBits = Cat(resultSignReg, exponentField, rounded(51, 0))
    val storedBits = Mux(
      overflow,
      Cat(resultSignReg, Fill(11, 1.U(1.W)), 0.U(52.W)),
      finiteBits
    )
    val exceptionFlags = Cat(
      false.B, false.B, overflow, underflow, inexact || overflow)
    publish(storedBits, exceptionFlags)
  }

  when(io.out.fire) {
    stateReg := Idle
  }
}

object EmitBinary64AddSubRneIterative extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary64AddSubRneIterative,
    Array("--target-dir", "build/binary64_add_sub_rne_iterative")
  )
}
