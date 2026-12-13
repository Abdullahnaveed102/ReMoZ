/*
 * ReMoZ | quantization | Binary32AddSubRneIterative
 *
 * - Input: in (Binary32AddSubRneRequest).
 * - Output: out (Binary32AddSubRneResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._

/**
  * Portable multi-cycle implementation of the generic IEEE-binary32
  * add/subtract contract.
  *
  * The datapath separates classification, alignment, significand arithmetic,
  * leading-zero detection, normalization, and rounding so no HardFloat
  * add-normalize-round cone remains in one cycle. It implements
  * round-to-nearest, ties-to-even, gradual subnormals, tininess after rounding,
  * infinity propagation, and a canonical quiet-NaN result. Exception flags are
  * invalid, infinite, overflow, underflow, and inexact from bit four to zero.
  *
  * One request is owned at a time. A result remains stable under backpressure,
  * and a new request is accepted only after the prior result retires. This
  * changes latency and initiation interval only; request/result semantics are
  * the same as [[Binary32AddSubRne]].
  */
class Binary32AddSubRneIterative extends Module {
  private object State extends ChiselEnum {
    val Idle, Classify, Align, AddMagnitudes, CountNormalization,
        ShiftNormalization, RoundPack, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32AddSubRneRequest))
    val out = Decoupled(new Binary32AddSubRneResult)
  })

  private val stateReg = RegInit(Idle)
  private val lhsReg = Reg(UInt(32.W))
  private val rhsReg = Reg(UInt(32.W))
  private val subtractReg = Reg(Bool())

  private val largerSigReg = Reg(UInt(24.W))
  private val smallerSigReg = Reg(UInt(24.W))
  private val largerExpReg = Reg(UInt(8.W))
  private val smallerExpReg = Reg(UInt(8.W))
  private val resultSignReg = Reg(Bool())
  private val sameSignReg = Reg(Bool())

  private val largerExtendedReg = Reg(UInt(27.W))
  private val smallerAlignedReg = Reg(UInt(27.W))
  private val magnitudeReg = Reg(UInt(28.W))
  private val normalizationShiftReg = Reg(UInt(5.W))
  private val normalizedReg = Reg(UInt(27.W))
  private val normalizedExpReg = Reg(UInt(9.W))
  private val resultReg = Reg(new Binary32AddSubRneResult)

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
    val signA = lhsReg(31)
    val signB = rhsReg(31) ^ subtractReg
    val expA = lhsReg(30, 23)
    val expB = rhsReg(30, 23)
    val fracA = lhsReg(22, 0)
    val fracB = rhsReg(22, 0)
    val nanA = expA.andR && fracA.orR
    val nanB = expB.andR && fracB.orR
    val signalingNaNA = nanA && !fracA(22)
    val signalingNaNB = nanB && !fracB(22)
    val infinityA = expA.andR && !fracA.orR
    val infinityB = expB.andR && !fracB.orR
    val zeroA = !expA.orR && !fracA.orR
    val zeroB = !expB.orR && !fracB.orR
    val invalidInfinity = infinityA && infinityB && (signA =/= signB)
    val invalid = signalingNaNA || signalingNaNB || invalidInfinity

    val effectiveBitsB = Cat(signB, rhsReg(30, 0))
    val infinityBitsA = Cat(signA, Fill(8, 1.U(1.W)), 0.U(23.W))
    val infinityBitsB = Cat(signB, Fill(8, 1.U(1.W)), 0.U(23.W))

    when(nanA || nanB || invalidInfinity) {
      publish("h7fc00000".U, Cat(invalid, 0.U(4.W)))
    }.elsewhen(infinityA) {
      publish(infinityBitsA, 0.U)
    }.elsewhen(infinityB) {
      publish(infinityBitsB, 0.U)
    }.elsewhen(zeroA && zeroB) {
      publish(Cat(signA && signB, 0.U(31.W)), 0.U)
    }.elsewhen(zeroA) {
      publish(effectiveBitsB, 0.U)
    }.elsewhen(zeroB) {
      publish(lhsReg, 0.U)
    }.otherwise {
      val effectiveExpA = Mux(expA === 0.U, 1.U(8.W), expA)
      val effectiveExpB = Mux(expB === 0.U, 1.U(8.W), expB)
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
    val boundedShift = exponentDifference(4, 0)
    val shifted = smallerExtended >> boundedShift
    val discarded = VecInit((0 until 27).map { bit =>
      smallerExtended(bit) && exponentDifference > bit.U
    }).asUInt.orR
    val shiftedWithSticky = Cat(
      shifted(26, 1),
      shifted(0) || discarded
    )
    val completelyShifted = Mux(
      smallerExtended.orR, 1.U(27.W), 0.U(27.W))

    largerExtendedReg := largerExtended
    smallerAlignedReg := Mux(
      exponentDifference >= 27.U,
      completelyShifted,
      shiftedWithSticky
    )
    stateReg := AddMagnitudes
  }

  when(stateReg === AddMagnitudes) {
    val larger = Cat(0.U(1.W), largerExtendedReg)
    val smaller = Cat(0.U(1.W), smallerAlignedReg)
    magnitudeReg := Mux(
      sameSignReg,
      larger + smaller,
      larger - smaller
    )
    stateReg := CountNormalization
  }

  when(stateReg === CountNormalization) {
    when(!magnitudeReg.orR) {
      // Exact cancellation is +0 in round-to-nearest mode.
      publish(0.U, 0.U)
    }.elsewhen(sameSignReg && magnitudeReg(27)) {
      // Preserve a sticky bit while dividing a carry-out significand by two.
      normalizedReg := Cat(
        magnitudeReg(27, 2),
        magnitudeReg(1) || magnitudeReg(0)
      )
      normalizedExpReg := largerExpReg + 1.U
      stateReg := RoundPack
    }.otherwise {
      val leadingZeros = PriorityEncoder(Reverse(magnitudeReg(26, 0)))
      val exponentLimitedShift = Mux(
        largerExpReg <= leadingZeros,
        largerExpReg - 1.U,
        leadingZeros
      )
      normalizationShiftReg := exponentLimitedShift(4, 0)
      normalizedExpReg := largerExpReg - exponentLimitedShift
      stateReg := ShiftNormalization
    }
  }

  when(stateReg === ShiftNormalization) {
    val shifted = magnitudeReg(26, 0) << normalizationShiftReg
    normalizedReg := shifted(26, 0)
    stateReg := RoundPack
  }

  when(stateReg === RoundPack) {
    val retained = normalizedReg(26, 3)
    val discarded = normalizedReg(2, 0)
    val roundUp = normalizedReg(2) &&
      (normalizedReg(1) || normalizedReg(0) || retained(0))
    val roundedWide = Cat(0.U(1.W), retained) + roundUp
    val roundedCarry = roundedWide(24)
    val rounded = Mux(
      roundedCarry,
      roundedWide(24, 1),
      roundedWide(23, 0)
    )
    val exponentAfterRounding = normalizedExpReg + roundedCarry
    val overflow = exponentAfterRounding >= 255.U
    val subnormal = exponentAfterRounding === 1.U && !rounded(23)
    val exponentField = Mux(
      subnormal,
      0.U(8.W),
      exponentAfterRounding(7, 0)
    )
    val inexact = discarded.orR
    val underflow = subnormal && inexact
    val finiteBits = Cat(resultSignReg, exponentField, rounded(22, 0))
    val storedBits = Mux(
      overflow,
      Cat(resultSignReg, Fill(8, 1.U(1.W)), 0.U(23.W)),
      finiteBits
    )
    val exceptionFlags = Cat(
      false.B,
      false.B,
      overflow,
      underflow,
      inexact || overflow
    )
    publish(storedBits, exceptionFlags)
  }

  when(io.out.fire) {
    stateReg := Idle
  }
}

/** Emits the portable multi-cycle binary32 add/subtract implementation. */
object EmitBinary32AddSubRneIterative extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32AddSubRneIterative,
    Array("--target-dir", "build/binary32_add_sub_rne_iterative")
  )
}
